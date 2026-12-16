use super::accounts::{account_rows, declare_system_schema, identity_columns, identity_rows};
#[cfg(test)]
use super::pause_before_publish;
use super::{Server, timestamp};
use crate::heap::{DUPLICATE_ID, HeapTable, check_index_key, key_of, row_key};
use crate::log_debug;
use crate::page_wal::sync_parent;
use crate::protocol::{
    IDENTITIES_TABLE, Row, SchemaColumn, StorageOp, TYPES_TABLE, TableSchemaWire, USERS_TABLE,
    blocked_table, valid_storage_name,
};
use crate::wal::{SchemaSwitch, WalOp};
use std::collections::{HashMap, HashSet};
use std::sync::atomic::Ordering;
use std::sync::{Arc, Mutex};

// 预检事务和单次写入，按 WAL 提交顺序发布数据与快照。

/// 按外到内的顺序列出领域类型及其基类型
pub(super) fn domain_layers(mut ty: &str) -> impl Iterator<Item = (&str, &str)> {
    std::iter::from_fn(move || {
        let (name, base) = ty
            .strip_prefix("domain(")?
            .strip_suffix(')')?
            .split_once(',')?;
        ty = base;
        Some((name, base))
    })
}

#[derive(Default)]
struct PendingIds {
    replaced: bool,
    counts: HashMap<Vec<u8>, usize>,
}

impl PendingIds {
    /// 按需读取键计数并叠加本组修改
    fn count<'a>(
        &'a mut self,
        server: &Server,
        table: &str,
        key: Vec<u8>,
    ) -> std::io::Result<&'a mut usize> {
        use std::collections::hash_map::Entry;
        match self.counts.entry(key) {
            Entry::Occupied(entry) => Ok(entry.into_mut()),
            Entry::Vacant(entry) => {
                let count = if self.replaced || !server.table_exists(table)? {
                    0
                } else {
                    server.with_existing_table(table, |heap| heap.id_key_count(entry.key()))?
                };
                Ok(entry.insert(count))
            }
        }
    }
}

impl Server {
    /// 把一条 WAL 操作落到磁盘
    pub(super) fn apply_op(&self, op: &WalOp, deleted: &mut Vec<Row>) -> std::io::Result<()> {
        match op {
            WalOp::Migrate {
                table,
                object_id,
                source,
                target,
            }
            | WalOp::ReplaceSchema {
                table,
                switch:
                    Some(SchemaSwitch {
                        object_id,
                        source,
                        target,
                    }),
                ..
            } => {
                let path = self.cfg.data_dir.join(format!("{table}.g{target}.db"));
                if !path.is_file() || path.is_symlink() {
                    return Err(std::io::Error::other("migration target missing"));
                }
                let mut current = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                let mut catalog = current.clone();
                catalog.set_generation(table, *object_id, source, target)?;
                if let WalOp::ReplaceSchema {
                    columns,
                    rows,
                    schema_version,
                    ..
                } = op
                {
                    catalog.set_columns_version(table, columns.clone(), *schema_version)?;
                    catalog.rebuild_stats(table, rows)?;
                } else {
                    catalog.mark_compacted(table)?;
                }
                catalog.save(self.catalog_path())?;
                *current = catalog;
                drop(current);
                self.generations
                    .write()
                    .map_err(|_| std::io::Error::other("generation lock poisoned"))?
                    .insert(table.clone(), target.clone());
                self.tables
                    .lock()
                    .map_err(|_| std::io::Error::other("table lock poisoned"))?
                    .remove(table);
                Ok(())
            }
            WalOp::Commit => Ok(()),
            WalOp::HideColumn {
                table,
                column,
                schema_version,
            } => {
                let mut c = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                c.remove_column_version(table, column, *schema_version)?;
                c.save(self.catalog_path())?;
                drop(c);
                if let Some(handle) = self
                    .tables
                    .lock()
                    .map_err(|_| std::io::Error::other("table lock poisoned"))?
                    .get(table)
                {
                    handle
                        .lock()
                        .map_err(|_| std::io::Error::other("heap lock poisoned"))?
                        .hide_column(column);
                }
                match crate::page_wal::remove(&self.index_path(table, column)) {
                    Ok(()) => Ok(()),
                    Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(()),
                    Err(e) => Err(e),
                }
            }
            WalOp::Compact { table, rows } => {
                self.with_table(table, |t| {
                    t.replace_all(rows)?;
                    t.flush()
                })?;
                let mut c = self.catalog.lock().unwrap();
                c.mark_compacted(table)?;
                c.rebuild_stats(table, rows)?;
                c.save(self.catalog_path())
            }
            WalOp::Accounts {
                accounts,
                removed,
                migrate_roles,
            } => {
                let rows = account_rows(accounts)?;
                let identities = identity_rows(accounts)?;
                for (table, records) in [(USERS_TABLE, &rows), (IDENTITIES_TABLE, &identities)] {
                    self.tables
                        .lock()
                        .map_err(|_| std::io::Error::other("table lock poisoned"))?
                        .remove(table);
                    for path in [self.table_path(table), self.index_path(table, "id")] {
                        // 账号 WAL 含完整快照，重建时一并清除旧页版本。
                        crate::page_wal::remove(&path)?;
                    }
                    self.with_table(table, |t| {
                        t.replace_all(records)?;
                        t.flush()
                    })?;
                }
                let legacy_roles = "__system_roles";
                let has_roles = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
                    .describe(legacy_roles)
                    .is_some();
                if has_roles && *migrate_roles {
                    self.with_existing_table(legacy_roles, |t| {
                        t.replace_all(&[])?;
                        t.flush()
                    })?;
                }
                let mut cleaned = Vec::new();
                for table in [
                    "__system_grants",
                    "__system_grant_options",
                    "__system_members",
                ] {
                    let exists = self
                        .catalog
                        .lock()
                        .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
                        .describe(table)
                        .is_some();
                    if exists && !removed.is_empty() {
                        let rows = self
                            .with_existing_table(table, |t| t.scan())?
                            .into_iter()
                            .filter(|r| {
                                !["role", "member"].iter().any(|field| {
                                    r.get(*field)
                                        .and_then(serde_json::Value::as_str)
                                        .is_some_and(|name| removed.iter().any(|old| old == name))
                                })
                            })
                            .collect::<Vec<_>>();
                        self.with_existing_table(table, |t| {
                            t.replace_all(&rows)?;
                            t.flush()
                        })?;
                        cleaned.push((table, rows));
                    }
                }
                let mut c = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                declare_system_schema(&mut c, &rows)?;
                c.rebuild_stats(IDENTITIES_TABLE, &identities)?;
                c.set_columns(IDENTITIES_TABLE, identity_columns())?;
                c.rebuild_stats(IDENTITIES_TABLE, &identities)?;
                c.mark_system(IDENTITIES_TABLE)?;
                c.add_index(IDENTITIES_TABLE, "user")?;
                c.identity_high_water = c
                    .identity_high_water
                    .max(accounts.iter().map(|a| a.id).max().unwrap_or(0));
                if has_roles && *migrate_roles {
                    c.rebuild_stats(legacy_roles, &[])?;
                }
                for (table, records) in cleaned {
                    c.rebuild_stats(table, &records)?;
                }
                c.save(self.catalog_path())
            }
            WalOp::Insert { table, row } => {
                self.with_table(table, |t| t.insert_row(row))?;
                let mut c = self.catalog.lock().unwrap();
                if c.record_insert(table, row)? {
                    c.save(self.catalog_path())?;
                }
                Ok(())
            }
            WalOp::InsertBatch { table, rows } => {
                self.with_table(table, |t| t.insert_rows(rows))?;
                let mut c = self.catalog.lock().unwrap();
                let mut changed = false;
                for r in rows {
                    if c.record_insert(table, r)? {
                        changed = true;
                    }
                }
                if changed {
                    c.save(self.catalog_path())?;
                }
                Ok(())
            }
            WalOp::DeleteKeys { table, keys } => {
                *deleted = self.with_table(table, |t| t.delete_by_keys(keys))?;
                let mut c = self.catalog.lock().unwrap();
                c.record_delete(table, deleted);
                Ok(())
            }
            WalOp::ReplaceAll { table, rows } => {
                self.with_table(table, |t| t.replace_all(rows))?;
                let mut c = self.catalog.lock().unwrap();
                c.rebuild_stats(table, rows)?;
                c.save(self.catalog_path())
            }
            WalOp::DropColumn {
                table,
                column,
                rows,
                schema_version,
            } => {
                self.with_table(table, |t| {
                    t.detach_index(column);
                    t.replace_all(rows)
                })?;
                let mut c = self.catalog.lock().unwrap();
                c.remove_column_version(table, column, *schema_version)?;
                c.rebuild_stats(table, rows)?;
                c.save(self.catalog_path())?;
                drop(c);
                crate::page_wal::remove(&self.index_path(table, column))?;
                Ok(())
            }
            WalOp::CreateTable {
                table,
                columns,
                object_id,
            } => {
                let generation = if self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
                    .describe(table)
                    .is_none()
                    && self.cfg.data_dir.join(format!("{table}.db")).exists()
                {
                    format!(
                        "{:032x}",
                        object_id
                            .ok_or_else(|| std::io::Error::other("new table object id missing"))?
                    )
                } else {
                    String::new()
                };
                self.generations
                    .write()
                    .map_err(|_| std::io::Error::other("generation lock poisoned"))?
                    .insert(table.clone(), generation.clone());
                self.with_table(table, |_t| Ok(()))?;
                let mut c = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                c.create_table_with_id(table, columns.clone(), *object_id)?;
                let id = c
                    .describe(table)
                    .ok_or_else(|| std::io::Error::other("new table catalog missing"))?
                    .object_id;
                c.set_generation(table, id, "", &generation)?;
                if table == TYPES_TABLE || table == "__system_object_acl" {
                    c.mark_system(table)?;
                }
                c.save(self.catalog_path())
            }
            WalOp::DropTable { table } => {
                let dropped_indexes: Vec<String> = {
                    let mut c = self
                        .catalog
                        .lock()
                        .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                    let idx = c
                        .describe(table)
                        .map(|s| s.indexes.iter().map(|i| i.column.clone()).collect())
                        .unwrap_or_default();
                    if c.describe(table).is_some() {
                        c.drop_table(table)?;
                        c.save(self.catalog_path())?;
                    }
                    idx
                };
                self.tables
                    .lock()
                    .map_err(|_| std::io::Error::other("table lock poisoned"))?
                    .remove(table);
                crate::page_wal::remove(&self.table_path(table))?;
                crate::page_wal::remove(&self.index_path(table, "id"))?;
                for col in dropped_indexes {
                    crate::page_wal::remove(&self.index_path(table, &col))?;
                }
                Ok(())
            }
            WalOp::CreateIndex { table, column } => self.apply_create_index(table, column),
            WalOp::DropIndex { table, column } => self.apply_drop_index(table, column),
            WalOp::ReplaceSchema {
                switch: None,
                table,
                columns,
                rows,
                schema_version,
            } => {
                let old_indexes: Vec<String> = {
                    let c = self
                        .catalog
                        .lock()
                        .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                    c.describe(table)
                        .map(|s| s.indexes.iter().map(|i| i.column.clone()).collect())
                        .unwrap_or_default()
                };
                self.with_table(table, |t| {
                    for col in &old_indexes {
                        t.detach_index(col);
                    }
                    t.set_hidden_columns(Default::default());
                    t.replace_all(rows)
                })?;
                let mut c = self.catalog.lock().unwrap();
                c.set_columns_version(table, columns.clone(), *schema_version)?;
                c.rebuild_stats(table, rows)?;
                c.save(self.catalog_path())?;
                drop(c);
                for col in old_indexes {
                    crate::page_wal::remove(&self.index_path(table, &col))?;
                }
                Ok(())
            }
        }
    }

    /// 先写 WAL 再改数据
    pub(super) fn write_via_wal(&self, mut op: WalOp) -> std::io::Result<()> {
        let _guard = self.write_lock.lock().unwrap();
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(std::io::Error::other("storage recovery required"));
        }
        self.normalize_decimal_write(&mut op)?;
        self.validate_op(&op)?;
        self.validate_domains(&op)?;
        if let WalOp::DeleteKeys { table, keys } = &op {
            let mut group = self.cascade_deletes(table, keys)?;
            if !group.is_empty() {
                group.push(op);
                return self.group_via_wal(&group);
            }
        }
        self.group_via_wal(std::slice::from_ref(&op))
    }

    /// 写日志前规范化定点数值
    fn normalize_decimal_write(&self, op: &mut WalOp) -> std::io::Result<()> {
        let catalog = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        let (table, rows): (&str, &mut [Row]) = match op {
            WalOp::Insert { table, row } => (table, std::slice::from_mut(row)),
            WalOp::InsertBatch { table, rows } | WalOp::ReplaceAll { table, rows } => (table, rows),
            WalOp::CreateTable { columns, .. } => {
                for column in columns {
                    decimal_parameters(&column.ty)?;
                }
                return Ok(());
            }
            WalOp::ReplaceSchema { columns, rows, .. } => {
                normalize_decimal_rows(rows, columns)?;
                return Ok(());
            }
            _ => return Ok(()),
        };
        if let Some(schema) = catalog.describe(table) {
            normalize_decimal_rows(rows, &schema.columns)?;
        }
        Ok(())
    }

    /// 校验命名类型引用与删除依赖
    fn validate_domains(&self, op: &WalOp) -> std::io::Result<()> {
        let catalog = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        match op {
            WalOp::CreateTable { columns, .. } | WalOp::ReplaceSchema { columns, .. } => {
                for column in columns {
                    let mut ty = column.ty.as_str();
                    while let Some(body) =
                        ty.strip_prefix("domain(").and_then(|s| s.strip_suffix(')'))
                    {
                        let (name, base) = body
                            .split_once(',')
                            .ok_or_else(|| std::io::Error::other("invalid domain type"))?;
                        let key = format!("__system_domain_{name}");
                        let definition = catalog.describe(&key).ok_or_else(|| {
                            std::io::Error::other(format!("unknown domain: {name}"))
                        })?;
                        if !definition
                            .columns
                            .iter()
                            .any(|c| c.name == "base" && c.ty == base)
                        {
                            return Err(std::io::Error::other(format!(
                                "domain base type mismatch: {name}"
                            )));
                        }
                        ty = base;
                    }
                }
            }
            WalOp::DropTable { table } => {
                if let Some(name) = table.strip_prefix("__system_domain_")
                    && catalog.all_tables().iter().any(|(_, schema)| {
                        schema.columns.iter().any(|c| {
                            !schema.dropped_columns.contains(&c.name)
                                && domain_layers(&c.ty).any(|(domain, _)| domain == name)
                        })
                    })
                {
                    return Err(std::io::Error::other(format!(
                        "domain is still used by a column: {name}"
                    )));
                }
            }
            _ => {}
        }
        Ok(())
    }

    /// 校验一条操作：命中被删的列就拒绝
    fn validate_op(&self, op: &WalOp) -> std::io::Result<()> {
        let c = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        let validate = |table: &str, rows: &[Row]| -> std::io::Result<()> {
            let Some(schema) = c.describe(table) else {
                return Ok(());
            };
            if let Some(name) = rows
                .iter()
                .flat_map(|r| r.keys())
                .find(|k| schema.dropped_columns.contains(*k))
            {
                return Err(std::io::Error::other(format!("unknown column: {name}")));
            }
            Ok(())
        };
        match op {
            WalOp::Insert { table, row } => validate(table, std::slice::from_ref(row))?,
            WalOp::InsertBatch { table, rows } | WalOp::ReplaceAll { table, rows } => {
                validate(table, rows)?
            }
            WalOp::HideColumn { table, column, .. }
                if !c
                    .describe(table)
                    .is_some_and(|s| s.columns.iter().any(|col| &col.name == column)) =>
            {
                return Err(std::io::Error::other(format!("unknown column: {column}")));
            }
            _ => {}
        }
        Ok(())
    }

    /// 持门后复查是否需要恢复
    pub(super) fn check_recovery(&self) -> std::io::Result<()> {
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(std::io::Error::other("storage recovery required"));
        }
        Ok(())
    }

    /// 共享门内串行归并版本日志，避免占用独占门
    pub(super) fn prepare_snapshot(&self) -> std::io::Result<()> {
        let _guard = self
            .write_lock
            .lock()
            .map_err(|_| std::io::Error::other("write lock poisoned"))?;
        self.mvcc.prepare_snapshot()
    }

    /// 共享门内预检，独占发布前复核提交点和写集
    pub(super) fn apply_transaction(
        &self,
        ops: &[StorageOp],
        commit: Option<(&str, &str)>,
    ) -> std::io::Result<()> {
        use std::io::Error;
        let (lsn, staged, mut prepared) = {
            let _read = self
                .gate
                .read()
                .map_err(|_| Error::other("storage read gate poisoned"))?;
            self.check_recovery()?;
            let staged = if let Some((token, checkpoint)) = commit {
                if self.domain_checkpoint()? != checkpoint {
                    return Err(Error::other("serialization_failure: commit point changed"));
                }
                Some(self.mvcc.commit_ops(token)?)
            } else {
                None
            };
            let prepared = self
                .prepare_transaction(staged.as_deref().unwrap_or(ops))
                .map_err(|err| {
                    if commit.is_some() && err.to_string().starts_with("foreign key") {
                        Error::other(format!("serialization_failure: {err}"))
                    } else {
                        err
                    }
                })?;
            if !prepared.is_empty() {
                self.prepare_snapshot()?;
            }
            (self.page_lsn.load(Ordering::Acquire), staged, prepared)
        };
        #[cfg(test)]
        pause_before_publish(&self.commit_barrier);
        let _write = self
            .gate
            .write()
            .map_err(|_| Error::other("storage write gate poisoned"))?;
        self.check_recovery()?;
        if let Some((token, checkpoint)) = commit {
            if self.domain_checkpoint()? != checkpoint {
                return Err(Error::other("serialization_failure: commit point changed"));
            }
            let current = self.mvcc.commit_ops(token)?;
            if !staged.is_some_and(|old| Arc::ptr_eq(&old, &current)) {
                return Err(Error::other(
                    "serialization_failure: transaction plan changed",
                ));
            }
        } else if self.page_lsn.load(Ordering::Acquire) != lsn {
            // 无快照令牌的直接写入按最新状态重做预检。
            prepared = self.prepare_transaction(ops)?;
        }
        if commit.is_none() || !prepared.is_empty() {
            let _guard = self
                .write_lock
                .lock()
                .map_err(|_| Error::other("write lock poisoned"))?;
            if let Err(error) = self.publish_group(&prepared) {
                if self.recovery_required.load(Ordering::Acquire) {
                    self.mvcc.fail_all()?;
                }
                return Err(error);
            }
        }
        if let Some((token, _)) = commit {
            self.mvcc.finish(token)?;
            drop(_write);
            self.collect_retired()?;
        }
        Ok(())
    }

    /// 规范化事务写集并预检行、索引和冲突
    fn prepare_transaction(&self, ops: &[StorageOp]) -> std::io::Result<Vec<WalOp>> {
        let mut wal_ops = Vec::with_capacity(ops.len());
        for op in ops {
            let table = op.table();
            if blocked_table(table) {
                return Err(std::io::Error::other("reserved system table"));
            }
            if !valid_storage_name(table) {
                return Err(std::io::Error::other("invalid table name"));
            }
            let mut wal_op = match op {
                StorageOp::Patch { .. } => {
                    return Err(std::io::Error::other("unresolved MVCC patch"));
                }
                StorageOp::Upsert { table, rows } => WalOp::InsertBatch {
                    table: table.clone(),
                    rows: rows.clone(),
                },
                StorageOp::Delete { table, ids } => WalOp::DeleteKeys {
                    table: table.clone(),
                    keys: ids.clone(),
                },
                StorageOp::Replace { table, rows } => WalOp::ReplaceAll {
                    table: table.clone(),
                    rows: rows.clone(),
                },
            };
            self.normalize_decimal_write(&mut wal_op)?;
            self.validate_op(&wal_op)?;
            wal_ops.push(wal_op);
        }
        self.validate_group(&wal_ops)?;
        Ok(wal_ops)
    }

    /// 按操作顺序预检新插入身份键冲突
    fn validate_insert_ids(&self, ops: &[WalOp]) -> std::io::Result<()> {
        let mut tables: HashMap<&str, PendingIds> = HashMap::new();
        for op in ops {
            let (table, rows) = match op {
                WalOp::Insert { table, row } => (table, std::slice::from_ref(row)),
                WalOp::InsertBatch { table, rows } => (table, rows.as_slice()),
                WalOp::DeleteKeys { table, keys } => {
                    let mut seen = HashSet::new();
                    for key in keys {
                        if seen.insert(key) {
                            let count = tables.entry(table).or_default().count(
                                self,
                                table,
                                key_of(*key).to_vec(),
                            )?;
                            *count = count.saturating_sub(1);
                        }
                    }
                    continue;
                }
                WalOp::ReplaceAll { table, rows }
                | WalOp::ReplaceSchema { table, rows, .. }
                | WalOp::DropColumn { table, rows, .. }
                | WalOp::Compact { table, rows } => {
                    let pending = tables.entry(table).or_default();
                    pending.replaced = true;
                    pending.counts.clear();
                    for row in rows {
                        if let Some(key) = row_key(row, "id") {
                            *pending.counts.entry(key).or_default() += 1;
                        }
                    }
                    continue;
                }
                WalOp::CreateTable { table, .. } | WalOp::DropTable { table } => {
                    tables.insert(
                        table,
                        PendingIds {
                            replaced: true,
                            counts: HashMap::new(),
                        },
                    );
                    continue;
                }
                WalOp::Migrate { .. }
                | WalOp::HideColumn { .. }
                | WalOp::Accounts { .. }
                | WalOp::CreateIndex { .. }
                | WalOp::DropIndex { .. }
                | WalOp::Commit => continue,
            };
            let pending = tables.entry(table).or_default();
            for row in rows {
                if let Some(key) = row_key(row, "id") {
                    let count = pending.count(self, table, key)?;
                    if *count > 0 {
                        return Err(std::io::Error::new(
                            std::io::ErrorKind::InvalidInput,
                            DUPLICATE_ID,
                        ));
                    }
                    *count = 1;
                }
            }
        }
        Ok(())
    }

    /// 预检并提交同一写门内准备的操作
    pub(super) fn group_via_wal(&self, ops: &[WalOp]) -> std::io::Result<()> {
        self.validate_group(ops)?;
        self.publish_group(ops)
    }

    /// 验证元组、索引键大小及身份键唯一性
    fn validate_group(&self, ops: &[WalOp]) -> std::io::Result<()> {
        for op in ops {
            let (table, rows) = match op {
                WalOp::Insert { table, row } => (table, std::slice::from_ref(row)),
                WalOp::InsertBatch { table, rows }
                | WalOp::ReplaceAll { table, rows }
                | WalOp::ReplaceSchema { table, rows, .. }
                | WalOp::DropColumn { table, rows, .. }
                | WalOp::Compact { table, rows } => (table, rows.as_slice()),
                WalOp::Migrate { .. }
                | WalOp::HideColumn { .. }
                | WalOp::Accounts { .. }
                | WalOp::DeleteKeys { .. }
                | WalOp::CreateTable { .. }
                | WalOp::DropTable { .. }
                | WalOp::CreateIndex { .. }
                | WalOp::DropIndex { .. }
                | WalOp::Commit => continue,
            };
            let mut columns = self.index_columns(table);
            if matches!(op, WalOp::ReplaceSchema { .. }) {
                columns.retain(|column| column == "id");
            }
            if let WalOp::DropColumn { column, .. } = op {
                columns.retain(|indexed| indexed != column);
            }
            for row in rows {
                HeapTable::check_row(row, &self.cfg)?;
                for column in &columns {
                    check_index_key(row, column, &self.cfg)?;
                }
            }
        }
        self.validate_insert_ids(ops)?;
        self.validate_references(ops)
    }

    /// 在写提交日志前完整写出新结构的堆和主索引
    pub(super) fn stage_schema(
        &self,
        table: &str,
        write: impl FnOnce(&mut HeapTable) -> std::io::Result<()>,
    ) -> std::io::Result<SchemaSwitch> {
        use std::io::Error;
        let schema = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?
            .describe(table)
            .cloned()
            .ok_or_else(|| Error::other("unknown table"))?;
        let target = format!("{:032x}", timestamp()?);
        let path = self.cfg.data_dir.join(format!("{table}.g{target}.db"));
        let index = path.with_extension("idx");
        if schema
            .columns
            .iter()
            .any(|col| !valid_storage_name(&col.name))
        {
            return Err(Error::other("cannot migrate invalid legacy column name"));
        }
        if target == schema.file_generation || index.try_exists()? || index.is_symlink() {
            return Err(Error::other("migration target already exists"));
        }
        std::fs::File::create_new(&path)?;
        let result = (|| {
            let mut shadow = HeapTable::open_with_indexes(
                &path,
                &[("id".to_owned(), index.clone())],
                self.cfg.page_size,
                self.cfg.btree_order,
                self.cfg.pool_size,
            )?;
            write(&mut shadow)?;
            shadow.flush()?;
            sync_parent(&path)
        })();
        if let Err(error) = result {
            crate::page_wal::remove(&path)?;
            crate::page_wal::remove(&index)?;
            return Err(error);
        }
        Ok(SchemaSwitch {
            object_id: schema.object_id,
            source: schema.file_generation,
            target,
        })
    }

    /// 发布已预检的写集，数据与版本同步后推进检查点
    fn publish_group(&self, ops: &[WalOp]) -> std::io::Result<()> {
        std::fs::create_dir_all(&self.cfg.data_dir)?;
        let wal = &self.wal;
        let mut ops = std::borrow::Cow::Borrowed(ops);
        if ops.iter().any(|op| {
            matches!(
                op,
                WalOp::CreateTable {
                    object_id: None,
                    ..
                }
            )
        }) {
            let mut catalog = self
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
            for op in ops.to_mut() {
                if let WalOp::CreateTable { object_id, .. } = op
                    && object_id.is_none()
                {
                    *object_id = Some(catalog.reserve_object_id()?);
                }
            }
        }
        let needs_schema_preview = {
            let catalog = self
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
            // 保守识别可能扩列的行，推导仍由目录负责
            let may_add_columns = |table: &str, row: &Row| {
                catalog.describe(table).is_none_or(|schema| {
                    row.keys().any(|name| {
                        !schema.columns.iter().any(|column| &column.name == name)
                            && !schema.dropped_columns.contains(name)
                    })
                })
            };
            ops.iter().any(|op| match op {
                WalOp::Insert { table, row } => may_add_columns(table, row),
                WalOp::InsertBatch { table, rows }
                | WalOp::ReplaceAll { table, rows }
                | WalOp::Compact { table, rows } => {
                    rows.iter().any(|row| may_add_columns(table, row))
                }
                WalOp::HideColumn { .. }
                | WalOp::DropColumn { .. }
                | WalOp::ReplaceSchema { .. } => true,
                WalOp::Migrate { .. }
                | WalOp::Accounts { .. }
                | WalOp::DeleteKeys { .. }
                | WalOp::CreateTable { .. }
                | WalOp::DropTable { .. }
                | WalOp::CreateIndex { .. }
                | WalOp::DropIndex { .. }
                | WalOp::Commit => false,
            })
        };
        if needs_schema_preview {
            let mut preview = self
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
                .clone();
            for op in ops.to_mut() {
                match op {
                    WalOp::HideColumn {
                        table,
                        column,
                        schema_version,
                    }
                    | WalOp::DropColumn {
                        table,
                        column,
                        schema_version,
                        ..
                    } => {
                        preview.remove_column(table, column)?;
                        *schema_version = Some(
                            preview
                                .describe(table)
                                .ok_or_else(|| std::io::Error::other("missing schema version"))?
                                .schema_version
                                .max(1),
                        );
                    }
                    WalOp::ReplaceSchema {
                        table,
                        columns,
                        schema_version,
                        ..
                    } => {
                        preview.set_columns(table, columns.clone())?;
                        *schema_version = Some(
                            preview
                                .describe(table)
                                .ok_or_else(|| std::io::Error::other("missing schema version"))?
                                .schema_version
                                .max(1),
                        );
                    }
                    WalOp::CreateTable {
                        table,
                        columns,
                        object_id,
                    } => preview.create_table_with_id(table, columns.clone(), *object_id)?,
                    WalOp::DropTable { table } => preview.drop_table(table)?,
                    WalOp::Insert { table, row } => preview.ensure_columns(table, row)?,
                    WalOp::InsertBatch { table, rows } | WalOp::ReplaceAll { table, rows } => {
                        for row in rows {
                            preview.ensure_columns(table, row)?;
                        }
                    }
                    _ => {}
                }
                if let WalOp::ReplaceSchema { table, rows, .. }
                | WalOp::DropColumn { table, rows, .. }
                | WalOp::Compact { table, rows } = op
                {
                    for row in rows {
                        preview.ensure_columns(table, row)?;
                    }
                }
            }
        }
        self.ensure_mvcc()?;
        let mut retired = Vec::new();
        if let std::borrow::Cow::Owned(changes) = &mut ops
            && let [
                WalOp::ReplaceSchema {
                    table,
                    rows,
                    switch,
                    ..
                },
            ] = changes.as_mut_slice()
        {
            retired.push(self.table_path(table));
            retired.extend(
                self.index_columns(table)
                    .iter()
                    .map(|col| self.index_path(table, col)),
            );
            *switch = Some(self.stage_schema(table, |heap| heap.replace_all(rows))?);
        }
        // 追加失败也可能已有完整提交帧，重启后由 WAL 决定。
        self.recovery_required.store(true, Ordering::Release);
        let commit_lsn = wal.append_group(&ops)?;
        self.page_lsn.store(commit_lsn, Ordering::Release);
        let mut deleted = Vec::new();
        for op in ops.iter() {
            let mut removed = Vec::new();
            self.apply_op(op, &mut removed)?;
            if let WalOp::DeleteKeys { table, .. } = op {
                deleted.push((table.clone(), removed));
            }
        }
        if matches!(ops.as_ref(), [WalOp::Migrate { .. }]) {
            // 影子堆和索引已同步，目录已落盘，逻辑行不变。
            self.mvcc.publish_compaction(commit_lsn)?;
        } else {
            for op in ops.iter() {
                self.flush_op_tables(op)?;
            }
            // 普通数据操作已逐表同步，目录和账号操作保留完整刷盘。
            if !ops.iter().all(|op| {
                matches!(
                    op,
                    WalOp::Insert { .. }
                        | WalOp::InsertBatch { .. }
                        | WalOp::DeleteKeys { .. }
                        | WalOp::ReplaceAll { .. }
                )
            }) {
                self.flush_all_tables()?;
            }
            self.publish_changed_mvcc(commit_lsn, &ops, &deleted)?;
        }
        wal.write_checkpoint(commit_lsn)?;
        wal.truncate_before(commit_lsn)?;
        let mut migrations = self
            .migrations
            .lock()
            .map_err(|_| std::io::Error::other("migration lock poisoned"))?;
        if !migrations.is_empty() {
            for op in ops.iter() {
                if let Some(delta) = op.table().and_then(|table| migrations.get_mut(table)) {
                    delta.record(op);
                } else if matches!(op, WalOp::Accounts { .. }) {
                    for (table, delta) in migrations.iter_mut() {
                        if crate::protocol::PRIVILEGE_TABLES.contains(&table.as_str()) {
                            delta.record(op);
                        }
                    }
                }
            }
        }
        self.recovery_required.store(false, Ordering::Release);
        if !retired.is_empty() {
            self.retired
                .lock()
                .map_err(|_| std::io::Error::other("retired file lock poisoned"))?
                .push((commit_lsn, retired));
            self.collect_retired()?;
        }
        log_debug!(core, "WAL committed group at LSN {}", commit_lsn);
        Ok(())
    }

    /// 在库门内读取版本发布所需的当前表
    fn version_tables(&self) -> std::io::Result<Vec<(TableSchemaWire, Vec<Row>)>> {
        self.catalog_schemas()
            .into_iter()
            .map(|schema| {
                self.with_existing_table(&schema.table, |heap| heap.scan())
                    .map(|rows| (schema, rows))
            })
            .collect()
    }

    /// 首次写入前导入旧格式堆，保留原文件
    pub(super) fn ensure_mvcc(&self) -> std::io::Result<()> {
        let checkpoint = self.wal.read_checkpoint()?.unwrap_or(0);
        let current = self.mvcc.csn()?;
        if current < checkpoint || !self.cfg.data_dir.join("mvcc.json").exists() {
            self.publish_mvcc(checkpoint)?;
        }
        Ok(())
    }

    /// 数据落盘后发布持久化行版本
    pub(super) fn publish_mvcc(&self, csn: u64) -> std::io::Result<()> {
        self.mvcc.publish(csn, self.version_tables()?)
    }

    /// 同键写入复用已刷盘行，无法对齐时按堆重建
    pub(super) fn publish_changed_mvcc(
        &self,
        csn: u64,
        ops: &[WalOp],
        deleted: &[(String, Vec<Row>)],
    ) -> std::io::Result<()> {
        if ops.iter().any(|op| matches!(op, WalOp::Accounts { .. })) {
            return self.publish_mvcc(csn);
        }
        let schemas = self.catalog_schemas();
        let find = |name: &str| schemas.iter().find(|s| s.table == name);
        let keyed = match ops {
            [WalOp::Insert { table, row }] => {
                find(table).map(|s| vec![(s, &[][..], std::slice::from_ref(row))])
            }
            [WalOp::InsertBatch { table, rows }] => {
                find(table).map(|s| vec![(s, &[][..], rows.as_slice())])
            }
            [
                WalOp::DeleteKeys { table, .. },
                WalOp::InsertBatch {
                    table: target,
                    rows,
                },
            ] if table == target && deleted.len() == 1 => {
                find(table).map(|s| vec![(s, deleted[0].1.as_slice(), rows.as_slice())])
            }
            _ if deleted.len() == ops.len() => deleted
                .iter()
                .map(|(name, rows)| Some((find(name)?, rows.as_slice(), &[][..])))
                .collect(),
            _ => None,
        };
        if let Some(changes) = keyed
            && self.mvcc.publish_keyed(csn, &changes)?
        {
            return Ok(());
        }
        let tables = schemas
            .iter()
            .filter(|schema| {
                ops.iter()
                    .any(|op| op.table() == Some(schema.table.as_str()))
            })
            .map(|schema| {
                self.with_existing_table(&schema.table, |heap| heap.scan())
                    .map(|rows| (schema.clone(), rows))
            })
            .collect::<std::io::Result<Vec<_>>>()?;
        self.mvcc.publish_changed(csn, schemas, tables)
    }

    /// 把打开的表都 fsync 一遍
    pub(super) fn flush_all_tables(&self) -> std::io::Result<()> {
        let handles: Vec<Arc<Mutex<HeapTable>>> = self
            .tables
            .lock()
            .map_err(|_| std::io::Error::other("table lock poisoned"))?
            .values()
            .cloned()
            .collect();
        for handle in handles {
            handle
                .lock()
                .map_err(|_| std::io::Error::other("heap lock poisoned"))?
                .flush()?;
        }
        Ok(())
    }

    /// 把涉及的表写回磁盘
    pub(super) fn flush_op_tables(&self, op: &WalOp) -> std::io::Result<()> {
        let table = match op {
            WalOp::HideColumn { .. } | WalOp::DropTable { .. } => return Ok(()),
            WalOp::Accounts { .. } => USERS_TABLE,
            _ => match op.table() {
                Some(table) => table,
                None => return Ok(()),
            },
        };
        self.with_table(table, |t| t.flush())
    }
}

/// 每批解析一次精度，再按原顺序规范化行
fn normalize_decimal_rows(rows: &mut [Row], columns: &[SchemaColumn]) -> std::io::Result<()> {
    let mut decimals = Vec::new();
    for column in columns {
        if let Some((precision, scale)) = decimal_parameters(&column.ty)? {
            decimals.push((&column.name, precision as usize, scale as usize));
        }
    }
    if decimals.is_empty() {
        return Ok(());
    }
    for row in rows {
        for &(name, precision, scale) in &decimals {
            let Some(value) = row.get_mut(name).filter(|v| !v.is_null()) else {
                continue;
            };
            let number = value
                .as_number()
                .ok_or_else(|| std::io::Error::other("invalid decimal value"))?;
            *value =
                serde_json::Value::Number(crate::decimal::normalize(number, precision, scale)?);
        }
    }
    Ok(())
}

/// 解析基础或命名定点类型参数
fn decimal_parameters(ty: &str) -> std::io::Result<Option<(i32, i32)>> {
    let mut base = ty.trim();
    while let Some(body) = base
        .strip_prefix("domain(")
        .and_then(|s| s.strip_suffix(')'))
    {
        base = body
            .split_once(',')
            .ok_or_else(|| std::io::Error::other("invalid domain type"))?
            .1
            .trim();
    }
    let normalized = crate::catalog::normalize_type(base);
    if normalized == "decimal" {
        return Ok(Some((10, 0)));
    }
    if !normalized.starts_with("decimal(") {
        return Ok(None);
    }
    let error = || std::io::Error::other("invalid decimal precision or scale");
    let body = normalized
        .strip_prefix("decimal(")
        .and_then(|s| s.strip_suffix(')'))
        .ok_or_else(error)?;
    let values = body
        .split(',')
        .map(|s| s.trim().parse::<i32>())
        .collect::<Result<Vec<_>, _>>()
        .map_err(|_| error())?;
    let (precision, scale) = match values.as_slice() {
        [p] => (*p, 0),
        [p, s] => (*p, *s),
        _ => return Err(error()),
    };
    if !(1..=308).contains(&precision) || scale < 0 || scale > precision {
        return Err(error());
    }
    Ok(Some((precision, scale)))
}
