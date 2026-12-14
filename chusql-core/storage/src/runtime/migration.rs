#[cfg(test)]
use super::pause_before_publish;
use super::{Server, timestamp};
use crate::heap::HeapTable;
use crate::log_info;
use crate::protocol::{Row, SchemaColumn};
use crate::wal::WalOp;
use std::sync::{Arc, Mutex};

// 迁移旧表、整理物理文件，并按快照回收已退役的文件。

/// 老目录里角色与授权表的旧名对照
const LEGACY_TABLE_RENAMES: [(&str, &str); 3] = [
    ("sys_roles", "__system_roles"),
    ("sys_grants", "__system_grants"),
    ("sys_members", "__system_members"),
];

/// 只缓存复制期间的小批量写入，大批改写改用最新快照。
#[derive(Default)]
pub(super) struct MigrationDelta {
    ops: Vec<WalOp>,
    size: usize,
    rebuild: bool,
}

impl MigrationDelta {
    /// 按提交顺序记录目标表变化，限制暂存行数
    pub(super) fn record(&mut self, op: &WalOp) {
        const LIMIT: usize = 4096;
        if self.rebuild {
            return;
        }
        self.size += match op {
            WalOp::Insert { .. } => 1,
            WalOp::InsertBatch { rows, .. } => rows.len().max(1),
            WalOp::DeleteKeys { keys, .. } => keys.len().max(1),
            WalOp::Migrate { .. } => return,
            _ => LIMIT + 1,
        };
        if self.size > LIMIT {
            self.rebuild = true;
            self.ops.clear();
        } else {
            self.ops.push(op.clone());
        }
    }

    /// 在影子堆按原顺序回放增删
    fn replay(self, shadow: &mut HeapTable) -> std::io::Result<()> {
        for op in self.ops {
            match op {
                WalOp::Insert { row, .. } => shadow.insert_row(&row)?,
                WalOp::InsertBatch { rows, .. } => shadow.insert_rows(&rows)?,
                WalOp::DeleteKeys { keys, .. } => {
                    shadow.delete_by_keys(&keys)?;
                }
                _ => return Err(std::io::Error::other("invalid migration delta")),
            }
        }
        Ok(())
    }
}

impl Server {
    /// 启动时重建列统计
    pub(super) fn rebuild_stats(&self) -> std::io::Result<()> {
        let names: Vec<String> = self.catalog.lock().unwrap().table_names();
        let mut touched = false;
        for table in names {
            if !self.table_path(&table).exists() {
                continue;
            }
            let rows = self.with_table(&table, |t| t.scan())?;
            let mut c = self.catalog.lock().unwrap();
            c.rebuild_stats(&table, &rows)?;
            touched = true;
        }
        if touched {
            let c = self.catalog.lock().unwrap();
            c.save(self.catalog_path())?;
        }
        Ok(())
    }

    /// 老数据迁移：类型名规范、缺列补 null
    pub(super) fn migrate_data(&self) -> std::io::Result<()> {
        self.migrate_table_names()?;
        let names: Vec<String> = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
            .table_names();
        for table in names {
            if !self.table_path(&table).exists() {
                continue;
            }
            let columns: Vec<SchemaColumn> = match self
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
                .describe(&table)
            {
                Some(schema) => schema.columns.clone(),
                None => continue,
            };
            let rows = self.with_existing_table(&table, |t| t.scan())?;
            if rows
                .iter()
                .all(|row| columns.iter().all(|c| row.contains_key(&c.name)))
            {
                continue;
            }
            let filled: Vec<Row> = rows
                .into_iter()
                .map(|mut row| {
                    for column in &columns {
                        row.entry(column.name.clone())
                            .or_insert(serde_json::Value::Null);
                    }
                    row
                })
                .collect();
            log_info!(core, "migrating {}: {} rows", table, filled.len());
            let op = WalOp::ReplaceAll {
                table,
                rows: filled,
            };
            self.write_via_wal(op)?;
        }
        let mut catalog = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        if catalog.normalize_types()? {
            catalog.save(self.catalog_path())?;
        }
        Ok(())
    }

    /// 老目录里的角色与授权表改到内部前缀
    fn migrate_table_names(&self) -> std::io::Result<()> {
        for (from, to) in LEGACY_TABLE_RENAMES {
            let indexes = {
                let c = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                match c.describe(from) {
                    Some(schema) if c.describe(to).is_none() => schema
                        .indexes
                        .iter()
                        .map(|i| i.column.clone())
                        .collect::<Vec<String>>(),
                    _ => continue,
                }
            };
            let generation = self
                .generations
                .read()
                .map_err(|_| std::io::Error::other("generation lock poisoned"))?
                .get(from)
                .cloned();
            if let Some(generation) = generation {
                self.generations
                    .write()
                    .map_err(|_| std::io::Error::other("generation lock poisoned"))?
                    .insert(to.to_owned(), generation);
            }
            self.rename_table_files(from, to, &indexes)?;
            {
                let mut c = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                if !c.rename_table(from, to)? {
                    continue;
                }
                c.save(self.catalog_path())?;
            }
            if let Ok(mut tables) = self.tables.lock() {
                tables.remove(from);
            }
            log_info!(core, "renamed system table {} to {}", from, to);
        }
        Ok(())
    }

    /// 把一张表的数据文件与索引文件改名
    fn rename_table_files(&self, from: &str, to: &str, indexes: &[String]) -> std::io::Result<()> {
        if !self.table_path(from).exists() {
            return Ok(());
        }
        crate::page_wal::rename(&self.table_path(from), &self.table_path(to))?;
        for column in std::iter::once("id").chain(indexes.iter().map(String::as_str)) {
            crate::page_wal::rename(&self.index_path(from, column), &self.index_path(to, column))?;
        }
        Ok(())
    }

    /// 固定目标表版本，与增量登记共用同一提交点
    pub(super) fn online_compact(&self, table: &str) -> std::io::Result<()> {
        use std::io::Error;
        let (schema, snapshot, columns) = {
            let _gate = self
                .gate
                .write()
                .map_err(|_| Error::other("storage gate poisoned"))?;
            self.check_recovery()?;
            self.ensure_mvcc()?;
            let schema = self
                .catalog
                .lock()
                .map_err(|_| Error::other("catalog lock poisoned"))?
                .describe(table)
                .cloned()
                .ok_or_else(|| Error::other("unknown table"))?;
            let snapshot = self.mvcc.table_snapshot(schema.object_id)?;
            let columns = self.index_columns(table);
            let mut migrations = self
                .migrations
                .lock()
                .map_err(|_| Error::other("migration lock poisoned"))?;
            if migrations.contains_key(table) {
                return Err(Error::other(
                    "serialization_failure: migration already running",
                ));
            }
            migrations.insert(table.to_owned(), MigrationDelta::default());
            (schema, snapshot, columns)
        };
        let result = self.copy_and_switch(table, schema, snapshot, columns);
        self.migrations
            .lock()
            .map_err(|_| Error::other("migration lock poisoned"))?
            .remove(table);
        result?;
        self.collect_retired()
    }

    /// 在门外复制与追平，复查源代次后发布
    fn copy_and_switch(
        &self,
        table: &str,
        schema: crate::catalog::TableSchema,
        snapshot: crate::mvcc::TableSnapshot,
        columns: Vec<String>,
    ) -> std::io::Result<()> {
        use std::io::Error;
        let source = schema.file_generation;
        let target = format!("{:032x}", timestamp()?);
        let prefix = format!("{table}.g{target}");
        let path = self.cfg.data_dir.join(format!("{prefix}.db"));
        let indexes: Vec<_> = columns
            .iter()
            .map(|column| {
                (
                    column.clone(),
                    self.cfg.data_dir.join(if column == "id" {
                        format!("{prefix}.idx")
                    } else {
                        format!("{prefix}.{column}.idx")
                    }),
                )
            })
            .collect();
        let mut publishing = false;
        if path.exists() || indexes.iter().any(|(_, file)| file.exists()) {
            return Err(Error::other("migration target already exists"));
        }
        let result = (|| {
            let mut shadow = HeapTable::open_with_indexes(
                &path,
                &indexes,
                self.cfg.page_size,
                self.cfg.btree_order,
                self.cfg.pool_size,
            )?;
            shadow.set_lsn(snapshot.csn);
            for row in snapshot.rows() {
                shadow.insert_row(row)?;
            }
            drop(snapshot);
            shadow.flush()?;
            #[cfg(unix)]
            std::fs::File::open(&self.cfg.data_dir)?.sync_all()?;
            {
                let _read = self
                    .gate
                    .read()
                    .map_err(|_| Error::other("storage read gate poisoned"))?;
                self.check_recovery()?;
                self.prepare_snapshot()?;
            }
            #[cfg(test)]
            pause_before_publish(&self.migration_barrier);

            let mut rounds = 0;
            let _gate = loop {
                let gate = self
                    .gate
                    .write()
                    .map_err(|_| Error::other("storage gate poisoned"))?;
                self.check_recovery()?;
                let catalog = self
                    .catalog
                    .lock()
                    .map_err(|_| Error::other("catalog lock poisoned"))?;
                let current = catalog.describe(table).ok_or_else(|| {
                    Error::other("serialization_failure: migration table removed")
                })?;
                if current.object_id != schema.object_id
                    || current.schema_version != schema.schema_version
                    || current.file_generation != source
                    || current
                        .indexes
                        .iter()
                        .map(|i| &i.column)
                        .ne(schema.indexes.iter().map(|i| &i.column))
                {
                    return Err(Error::other(
                        "serialization_failure: migration schema changed",
                    ));
                }
                drop(catalog);
                let csn = self.mvcc.csn()?;
                if self.wal.read_checkpoint()?.unwrap_or(0) != csn {
                    return Err(Error::other(
                        "serialization_failure: migration commit point changed",
                    ));
                }
                let delta = {
                    let mut migrations = self
                        .migrations
                        .lock()
                        .map_err(|_| Error::other("migration lock poisoned"))?;
                    std::mem::take(
                        migrations
                            .get_mut(table)
                            .ok_or_else(|| Error::other("migration missing"))?,
                    )
                };
                if delta.size == 0 {
                    break gate;
                }
                shadow.set_lsn(csn);
                // 持续写入时只允许最后一小批在门内完成。
                if rounds >= 3 && delta.size <= 64 {
                    delta.replay(&mut shadow)?;
                    shadow.flush()?;
                    break gate;
                }
                if rounds >= 8 {
                    return Err(Error::other(
                        "serialization_failure: migration cannot catch up",
                    ));
                }
                let reload = if delta.rebuild {
                    Some(self.mvcc.table_snapshot(schema.object_id)?)
                } else {
                    None
                };
                drop(gate);
                if let Some(snapshot) = reload {
                    shadow.replace_all(&[])?;
                    for row in snapshot.rows() {
                        shadow.insert_row(row)?;
                    }
                } else {
                    delta.replay(&mut shadow)?;
                }
                shadow.flush()?;
                rounds += 1;
            };
            shadow.set_hidden_columns(schema.dropped_columns.into_iter().collect());
            let mut old = vec![self.table_path(table)];
            old.extend(columns.iter().map(|column| self.index_path(table, column)));
            publishing = true;
            self.write_via_wal(WalOp::Migrate {
                table: table.to_owned(),
                object_id: schema.object_id,
                source,
                target,
            })?;
            self.tables
                .lock()
                .map_err(|_| Error::other("table lock poisoned"))?
                .insert(table.to_owned(), Arc::new(Mutex::new(shadow)));
            self.retired
                .lock()
                .map_err(|_| Error::other("retired file lock poisoned"))?
                .push((self.mvcc.csn()?, old));
            Ok(())
        })();
        // 进入 WAL 发布后即使返回错误，也须保留目标供恢复。
        if result.is_err() && !publishing {
            crate::page_wal::remove(&path)?;
            for (_, index) in &indexes {
                crate::page_wal::remove(index)?;
            }
        }
        result
    }

    /// 启动恢复完成后删除未发布和退役的文件代次
    pub(super) fn cleanup_generations(&self) -> std::io::Result<()> {
        let active = self
            .generations
            .read()
            .map_err(|_| std::io::Error::other("generation lock poisoned"))?
            .clone();
        for entry in std::fs::read_dir(&self.cfg.data_dir)? {
            let entry = entry?;
            if !entry.file_type()?.is_file() {
                continue;
            }
            let name = entry.file_name();
            let Some(name) = name.to_str() else {
                continue;
            };
            if let Some((table, rest)) = name.split_once(".g") {
                let Some((generation, suffix)) = rest.split_once('.') else {
                    continue;
                };
                if generation.len() == 32
                    && crate::catalog::valid_generation(generation)
                    && (suffix == "db"
                        || suffix == "idx"
                        || suffix.starts_with("db.")
                        || suffix.ends_with(".idx")
                        || suffix.contains(".idx."))
                    && active
                        .get(table)
                        .is_none_or(|current| current != generation)
                {
                    std::fs::remove_file(entry.path())?;
                }
            } else if let Some((table, suffix)) = name.split_once('.')
                && active
                    .get(table)
                    .is_some_and(|generation| !generation.is_empty())
                && (suffix == "db"
                    || suffix == "idx"
                    || suffix.starts_with("db.")
                    || suffix.ends_with(".idx")
                    || suffix.contains(".idx."))
            {
                std::fs::remove_file(entry.path())?;
            }
        }
        #[cfg(unix)]
        std::fs::File::open(&self.cfg.data_dir)?.sync_all()?;
        Ok(())
    }

    /// 最老快照越过切换点后回收退役文件
    pub(super) fn collect_retired(&self) -> std::io::Result<()> {
        let mut retired = self
            .retired
            .lock()
            .map_err(|_| std::io::Error::other("retired file lock poisoned"))?;
        if retired.is_empty() {
            return Ok(());
        }
        let oldest = self.mvcc.oldest_snapshot()?;
        let mut index = 0;
        while index < retired.len() {
            if oldest.is_none_or(|snapshot| snapshot >= retired[index].0) {
                for path in &retired[index].1 {
                    crate::page_wal::remove(path)?;
                }
                retired.remove(index);
            } else {
                index += 1;
            }
        }
        Ok(())
    }

    /// 经 WAL 重排存活行并回收跨页空洞
    pub(super) fn compact_table(&self, table: &str) -> std::io::Result<()> {
        let rows = self.with_existing_table(table, |t| t.scan())?;
        let op = WalOp::Compact {
            table: table.to_string(),
            rows,
        };
        self.write_via_wal(op)
    }

    /// 启动时整理：把还留着隐藏列的表逐张重写
    pub(super) fn compact_tables(&self) -> std::io::Result<()> {
        let tables = {
            let c = self
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
            c.dropped_tables()
        };
        for table in tables {
            log_info!(core, "compacting table {}", table);
            self.compact_table(&table)?;
        }
        Ok(())
    }
}
