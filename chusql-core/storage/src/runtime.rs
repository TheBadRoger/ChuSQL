use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, RwLock};

use crate::catalog::Catalog;
use crate::config::{self, Config, Loaded};
use crate::heap::{
    DUPLICATE_ID, HeapTable, check_index_key, enum_rank, key_of, row_key, scalar_int,
};
use crate::log;
use crate::page_wal::sync_parent;
use crate::protocol::{
    Account, ColumnStatWire, IDENTITIES_TABLE, IndexWire, Request, Response, Row, SchemaColumn,
    StorageOp, TYPES_TABLE, TableSchemaWire, USERS_TABLE, blocked_table, reserved_table,
    valid_storage_name,
};
use crate::wal::{SchemaSwitch, Wal, WalOp, committed_ops, records_after};
use crate::{log_debug, log_error, log_info, log_warn};

// 进程内存储运行时：Haskell 侧经 ffi.rs 调进来。
// request_line 的语义等同原来的「一行 JSON 请求 → 一行 JSON 响应」套接字协议。

/// 按外到内的顺序列出领域类型及其基类型
fn domain_layers(mut ty: &str) -> impl Iterator<Item = (&str, &str)> {
    std::iter::from_fn(move || {
        let (name, base) = ty
            .strip_prefix("domain(")?
            .strip_suffix(')')?
            .split_once(',')?;
        ty = base;
        Some((name, base))
    })
}

struct Server {
    cfg: Config,
    tables: Mutex<HashMap<String, Arc<Mutex<HeapTable>>>>,
    write_lock: Mutex<()>,
    gate: RwLock<()>,
    catalog: Mutex<Catalog>,
    wal: Wal,
    recovery_required: AtomicBool,
    page_lsn: AtomicU64,
    mvcc: crate::mvcc::Mvcc,
    generations: RwLock<HashMap<String, String>>,
    migrations: Mutex<HashMap<String, MigrationDelta>>,
    retired: Mutex<Vec<(u64, Vec<PathBuf>)>>,
    #[cfg(test)]
    migration_barrier: Mutex<Option<Arc<std::sync::Barrier>>>,
    #[cfg(test)]
    commit_barrier: Mutex<Option<Arc<std::sync::Barrier>>>,
}

/// 只缓存复制期间的小批量写入，大批改写改用最新快照。
#[derive(Default)]
struct MigrationDelta {
    ops: Vec<WalOp>,
    size: usize,
    rebuild: bool,
}

impl MigrationDelta {
    /// 按提交顺序记录目标表变化，限制暂存行数
    fn record(&mut self, op: &WalOp) {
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

type TableDescription = (Vec<SchemaColumn>, u64, Vec<IndexWire>, Vec<ColumnStatWire>);

impl Server {
    /// 读取受保护的对象权限快照
    fn object_acl_read(&self) -> std::io::Result<Vec<Row>> {
        if !self.table_exists("__system_object_acl")? {
            return Ok(Vec::new());
        }
        let rows = self.with_existing_table("__system_object_acl", |table| table.scan())?;
        let mut payload = String::new();
        for (index, row) in rows.iter().enumerate() {
            if row.get("id").and_then(|value| value.as_u64()) != Some(index as u64 + 1) {
                return Err(std::io::Error::other("invalid object ACL chunk sequence"));
            }
            payload.push_str(
                row.get("payload")
                    .and_then(|value| value.as_str())
                    .ok_or_else(|| std::io::Error::other("invalid object ACL chunk"))?,
            );
        }
        if rows.is_empty() {
            return Err(std::io::Error::other("empty object ACL snapshot"));
        }
        Ok(vec![
            serde_json::from_value(serde_json::json!({"id":1,"payload":payload}))
                .map_err(std::io::Error::other)?,
        ])
    }

    /// 比较并原子替换对象权限快照
    fn object_acl_replace(&self, expected: Option<&str>, payload: &str) -> std::io::Result<()> {
        let rows = self.object_acl_read()?;
        let current = rows
            .first()
            .and_then(|row| row.get("payload"))
            .and_then(|value| value.as_str());
        if current != expected {
            return Err(std::io::Error::other("object ACL changed concurrently"));
        }
        let _: serde_json::Value = serde_json::from_str(payload).map_err(std::io::Error::other)?;
        let mut ops = Vec::new();
        if !self.table_exists("__system_object_acl")? {
            ops.push(WalOp::CreateTable {
                table: "__system_object_acl".into(),
                columns: vec![
                    SchemaColumn {
                        name: "id".into(),
                        ty: "int".into(),
                        ..Default::default()
                    },
                    SchemaColumn {
                        name: "payload".into(),
                        ty: "str".into(),
                        ..Default::default()
                    },
                ],
                object_id: None,
            });
        }
        let chars: Vec<char> = payload.chars().collect();
        let rows = chars
            .chunks(256)
            .enumerate()
            .map(|(index, chunk)| {
                serde_json::from_value(
                    serde_json::json!({"id":index + 1,"payload":chunk.iter().collect::<String>()}),
                )
                .map_err(std::io::Error::other)
            })
            .collect::<std::io::Result<Vec<Row>>>()?;
        ops.push(WalOp::ReplaceAll {
            table: "__system_object_acl".into(),
            rows,
        });
        self.group_via_wal(&ops)
    }

    /// 新建服务器状态
    fn new(cfg: Config) -> std::io::Result<Self> {
        std::fs::create_dir_all(&cfg.data_dir)?;
        let path = cfg.data_dir.join("catalog.json");
        if cfg.data_dir.is_symlink()
            || (path.try_exists()? && path.metadata()?.len() == 0)
            || (!path.try_exists()? && std::fs::read_dir(&cfg.data_dir)?.next().is_some())
        {
            return Err(std::io::Error::other("missing or empty database catalog"));
        }
        let catalog = Catalog::load(&path)?;
        catalog.save(&path)?;
        Self::from_catalog(cfg, catalog)
    }

    /// 用已保存的字典绑定运行时和最终文件路径
    fn from_catalog(cfg: Config, catalog: Catalog) -> std::io::Result<Self> {
        let wal = Wal::new(cfg.data_dir.join("wal.log"));
        let mvcc = crate::mvcc::Mvcc::open(&cfg.data_dir)?;
        let generations = catalog
            .all_tables()
            .into_iter()
            .map(|(name, schema)| (name.to_owned(), schema.file_generation.clone()))
            .collect();
        Ok(Server {
            cfg,
            tables: Mutex::new(HashMap::new()),
            write_lock: Mutex::new(()),
            gate: RwLock::new(()),
            catalog: Mutex::new(catalog),
            wal,
            recovery_required: AtomicBool::new(false),
            page_lsn: AtomicU64::new(0),
            mvcc,
            generations: RwLock::new(generations),
            migrations: Mutex::new(HashMap::new()),
            retired: Mutex::new(Vec::new()),
            #[cfg(test)]
            migration_barrier: Mutex::new(None),
            #[cfg(test)]
            commit_barrier: Mutex::new(None),
        })
    }

    /// 返回当前物理文件前缀
    fn file_prefix(&self, table: &str) -> String {
        let map = self.generations.read().expect("generation lock poisoned");
        match map.get(table).filter(|generation| !generation.is_empty()) {
            Some(generation) => format!("{table}.g{generation}"),
            None => table.to_owned(),
        }
    }

    /// 表名映射到当前数据文件
    fn table_path(&self, table: &str) -> PathBuf {
        self.cfg
            .data_dir
            .join(format!("{}.db", self.file_prefix(table)))
    }

    /// 表与列映射到当前索引文件
    fn index_path(&self, table: &str, column: &str) -> PathBuf {
        let prefix = self.file_prefix(table);
        self.cfg.data_dir.join(if column == "id" {
            format!("{prefix}.idx")
        } else {
            format!("{prefix}.{column}.idx")
        })
    }

    /// 数据字典文件
    fn catalog_path(&self) -> PathBuf {
        self.cfg.data_dir.join("catalog.json")
    }

    /// 仅数据字典决定表是否存在
    fn table_exists(&self, table: &str) -> std::io::Result<bool> {
        let catalog = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        Ok(catalog.describe(table).is_some())
    }

    /// 一张表该开哪些索引
    fn index_columns(&self, table: &str) -> Vec<String> {
        let mut cols = vec!["id".to_string()];
        let c = self.catalog.lock().unwrap();
        if let Some(s) = c.describe(table) {
            for i in &s.indexes {
                if !cols.contains(&i.column) {
                    cols.push(i.column.clone());
                }
            }
        }
        cols
    }

    /// 拿表句柄（缓存复用）
    fn table_handle(&self, table: &str) -> std::io::Result<Arc<Mutex<HeapTable>>> {
        if let Some(h) = self.tables.lock().unwrap().get(table) {
            return Ok(h.clone());
        }
        let columns = self.index_columns(table);
        let hidden = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
            .describe(table)
            .map(|s| s.dropped_columns.iter().cloned().collect())
            .unwrap_or_default();
        let paths: Vec<(String, PathBuf)> = columns
            .iter()
            .map(|c| (c.clone(), self.index_path(table, c)))
            .collect();

        let mut map = self.tables.lock().unwrap();
        if let Some(h) = map.get(table) {
            return Ok(h.clone());
        }
        std::fs::create_dir_all(&self.cfg.data_dir)?;
        let mut t = HeapTable::open_with_indexes(
            self.table_path(table),
            &paths,
            self.cfg.page_size,
            self.cfg.btree_order,
            self.cfg.pool_size,
        )?;
        t.set_hidden_columns(hidden);
        let h = Arc::new(Mutex::new(t));
        map.insert(table.to_string(), h.clone());
        Ok(h)
    }

    /// 在表上跑闭包
    fn with_table<R>(
        &self,
        table: &str,
        f: impl FnOnce(&mut HeapTable) -> std::io::Result<R>,
    ) -> std::io::Result<R> {
        let h = self.table_handle(table)?;
        let mut guard = h.lock().unwrap();
        guard.set_lsn(self.page_lsn.load(Ordering::Acquire));
        f(&mut guard)
    }

    /// 请求带列名时逐个查字典
    fn check_columns(&self, table: &str, columns: Option<&[String]>) -> std::io::Result<()> {
        let Some(cols) = columns else {
            return Ok(());
        };
        let c = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        let schema = c
            .describe(table)
            .ok_or_else(|| std::io::Error::other(format!("unknown table: {table}")))?;
        for col in cols {
            if !schema.columns.iter().any(|c| &c.name == col) {
                return Err(std::io::Error::other(format!("unknown column: {col}")));
            }
        }
        Ok(())
    }

    /// 分片只读扫描：独立句柄读一段连续页，不经表锁
    fn scan_shard(
        &self,
        table: &str,
        columns: Option<&[String]>,
        shard: u32,
        shards: u32,
        byte_limit: Option<usize>,
    ) -> std::io::Result<Vec<Row>> {
        if shards == 0 || shard >= shards {
            return Err(std::io::Error::other("invalid shard range"));
        }
        if !self.table_exists(table)? {
            return Err(std::io::Error::new(
                std::io::ErrorKind::NotFound,
                format!("unknown table: {}", table),
            ));
        }
        let hidden: HashSet<String> = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
            .describe(table)
            .map(|s| s.dropped_columns.iter().cloned().collect())
            .unwrap_or_default();
        let mut t = HeapTable::open(
            self.table_path(table),
            self.cfg.page_size,
            self.cfg.pool_size,
        )?;
        t.set_hidden_columns(hidden);
        let n = t.num_pages()?;
        let chunk = n.div_ceil(u64::from(shards));
        let from = u64::from(shard).saturating_mul(chunk).min(n);
        let to = u64::from(shard + 1).saturating_mul(chunk).min(n);
        t.scan_columns_pages(columns, from, to, byte_limit)
    }

    /// 表不存在就报错
    fn with_existing_table<R>(
        &self,
        table: &str,
        f: impl FnOnce(&mut HeapTable) -> std::io::Result<R>,
    ) -> std::io::Result<R> {
        if !self.table_exists(table)? {
            return Err(std::io::Error::new(
                std::io::ErrorKind::NotFound,
                format!("unknown table: {}", table),
            ));
        }
        self.with_table(table, f)
    }

    /// 把一条 WAL 操作落到磁盘
    fn apply_op(&self, op: &WalOp, deleted: &mut Vec<Row>) -> std::io::Result<()> {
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
                        std::fs::File::create(path)?.sync_all()?;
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
    fn write_via_wal(&self, mut op: WalOp) -> std::io::Result<()> {
        let _guard = self.write_lock.lock().unwrap();
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(std::io::Error::other("storage recovery required"));
        }
        self.normalize_decimal_write(&mut op)?;
        self.validate_op(&op)?;
        self.validate_domains(&op)?;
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
    fn check_recovery(&self) -> std::io::Result<()> {
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(std::io::Error::other("storage recovery required"));
        }
        Ok(())
    }

    /// 共享门内串行归并版本日志，避免占用独占门
    fn prepare_snapshot(&self) -> std::io::Result<()> {
        let _guard = self
            .write_lock
            .lock()
            .map_err(|_| std::io::Error::other("write lock poisoned"))?;
        self.mvcc.prepare_snapshot()
    }

    /// 共享门内预检，独占发布前复核提交点和写集
    fn apply_transaction(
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
            let prepared = self.prepare_transaction(staged.as_deref().unwrap_or(ops))?;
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
            let table = match op {
                StorageOp::Upsert { table, .. }
                | StorageOp::Delete { table, .. }
                | StorageOp::Replace { table, .. } => table,
            };
            if blocked_table(table) {
                return Err(std::io::Error::other("reserved system table"));
            }
            if !valid_storage_name(table) {
                return Err(std::io::Error::other("invalid table name"));
            }
            let mut wal_op = match op {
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
    fn group_via_wal(&self, ops: &[WalOp]) -> std::io::Result<()> {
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
                HeapTable::encode_row(row, self.cfg.page_size)?;
                for column in &columns {
                    check_index_key(row, column, self.cfg.page_size, self.cfg.btree_order)?;
                }
            }
        }
        self.validate_insert_ids(ops)
    }

    /// 在写提交日志前完整写出新结构的堆和主索引
    fn stage_schema(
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
            self.apply_op(op, &mut deleted)?;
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
    fn ensure_mvcc(&self) -> std::io::Result<()> {
        let checkpoint = self.wal.read_checkpoint()?.unwrap_or(0);
        let current = self.mvcc.csn()?;
        if current < checkpoint || !self.cfg.data_dir.join("mvcc.json").exists() {
            self.publish_mvcc(checkpoint)?;
        }
        Ok(())
    }

    /// 数据落盘后发布持久化行版本
    fn publish_mvcc(&self, csn: u64) -> std::io::Result<()> {
        self.mvcc.publish(csn, self.version_tables()?)
    }

    /// 同键写入复用已刷盘行，无法对齐时按堆重建
    fn publish_changed_mvcc(
        &self,
        csn: u64,
        ops: &[WalOp],
        deleted: &[Row],
    ) -> std::io::Result<()> {
        if ops.iter().any(|op| matches!(op, WalOp::Accounts { .. })) {
            return self.publish_mvcc(csn);
        }
        let schemas = self.catalog_schemas();
        let keyed = match ops {
            [WalOp::DeleteKeys { table, .. }] => Some((table, &[][..])),
            [
                WalOp::DeleteKeys { table, .. },
                WalOp::InsertBatch {
                    table: target,
                    rows,
                },
            ] if table == target => Some((table, rows.as_slice())),
            _ => None,
        };
        if let Some((name, inserted)) = keyed
            && let Some(schema) = schemas.iter().find(|s| s.table == *name)
            && self.mvcc.publish_keyed(csn, schema, deleted, inserted)?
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
    fn flush_all_tables(&self) -> std::io::Result<()> {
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
    fn flush_op_tables(&self, op: &WalOp) -> std::io::Result<()> {
        let table = match op {
            WalOp::HideColumn { .. } => return Ok(()),
            WalOp::Commit => return Ok(()),
            // 删表后不需要写回
            WalOp::DropTable { .. } => return Ok(()),
            WalOp::Accounts { .. } => USERS_TABLE,
            WalOp::Migrate { table, .. }
            | WalOp::Insert { table, .. }
            | WalOp::InsertBatch { table, .. }
            | WalOp::DeleteKeys { table, .. }
            | WalOp::ReplaceAll { table, .. }
            | WalOp::DropColumn { table, .. }
            | WalOp::Compact { table, .. }
            | WalOp::CreateTable { table, .. }
            | WalOp::CreateIndex { table, .. }
            | WalOp::DropIndex { table, .. }
            | WalOp::ReplaceSchema { table, .. } => table,
        };
        self.with_table(table, |t| t.flush())
    }

    /// 重放残留 WAL：检查点之后的已提交组重放，未提交组丢弃
    fn recover_wal(&self) -> std::io::Result<()> {
        std::fs::create_dir_all(&self.cfg.data_dir)?;
        let wal = &self.wal;
        let checkpoint = wal.read_checkpoint()?.unwrap_or(0);
        let scan = wal.read_all()?;
        let latest_commit = scan
            .records
            .iter()
            .filter(|(_, op)| matches!(op, WalOp::Commit))
            .map(|(lsn, _)| *lsn)
            .max()
            .unwrap_or(checkpoint);
        if self.mvcc.csn()? > checkpoint.max(latest_commit) {
            return Err(std::io::Error::other(
                "MVCC version is ahead of recoverable WAL",
            ));
        }
        if scan.records.is_empty() {
            if wal.path().exists() {
                wal.truncate_to(scan.good_len)?;
            }
            return Ok(());
        }
        // 检查点以内的记录已经落盘，直接按边界截掉
        let pending = records_after(&scan.records, checkpoint);
        let records = committed_ops(&pending);
        if records.is_empty() {
            log_warn!(core, "discarding uncommitted WAL records");
            // 边界之后的都是没提交的尾巴，直接丢
            wal.truncate_after(checkpoint)?;
            return Ok(());
        }
        let max_lsn = pending
            .iter()
            .rev()
            .find(|(_, op)| *op == WalOp::Commit)
            .map(|(lsn, _)| *lsn)
            .or_else(|| records.last().map(|(lsn, _)| *lsn))
            .unwrap_or(0);
        log_warn!(core, "replaying {} committed WAL records", records.len());
        self.page_lsn.store(max_lsn, Ordering::Release);
        self.rebuild_recovery_indexes(&records)?;
        for (_, op) in &records {
            self.replay_op(op)?;
            self.flush_op_tables(op)?;
        }
        self.flush_all_tables()?;
        self.publish_mvcc(max_lsn)?;
        wal.write_checkpoint(max_lsn)?;
        wal.truncate_before(max_lsn)?;
        log_info!(core, "WAL replay complete");
        Ok(())
    }

    /// 恢复前丢弃受影响的派生索引以免残缺根阻断重放
    fn rebuild_recovery_indexes(&self, records: &[(u64, WalOp)]) -> std::io::Result<()> {
        let mut tables = HashSet::new();
        for (_, op) in records {
            if matches!(
                op,
                WalOp::ReplaceSchema {
                    switch: Some(_),
                    ..
                }
            ) {
                continue;
            }
            if let Some(table) = op.table() {
                tables.insert(table.to_string());
            }
            if matches!(op, WalOp::Accounts { .. }) {
                tables.extend(
                    self.catalog
                        .lock()
                        .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
                        .table_names(),
                );
            }
        }
        for table in tables {
            self.tables
                .lock()
                .map_err(|_| std::io::Error::other("table lock poisoned"))?
                .remove(&table);
            for column in self.index_columns(&table) {
                crate::page_wal::remove(&self.index_path(&table, &column))?;
            }
        }
        Ok(())
    }

    /// 重放一条操作：数据已经生效的不再重复写
    fn replay_op(&self, op: &WalOp) -> std::io::Result<()> {
        if let WalOp::ReplaceSchema {
            table,
            switch: Some(switch),
            rows,
            ..
        } = op
        {
            let path = self
                .cfg
                .data_dir
                .join(format!("{table}.g{}.db", switch.target));
            if !path.is_file() || path.is_symlink() {
                return Err(std::io::Error::other("schema migration target missing"));
            }
            let mut heap = HeapTable::open_with_indexes(
                &path,
                &[],
                self.cfg.page_size,
                self.cfg.btree_order,
                self.cfg.pool_size,
            )?;
            if heap.scan()? != *rows {
                return Err(std::io::Error::other(
                    "schema migration rows differ from WAL",
                ));
            }
        }
        if !matches!(op, WalOp::ReplaceAll { .. }) && self.op_already_applied(op)? {
            log_debug!(core, "WAL record already applied, skipping");
            return Ok(());
        }
        self.apply_op(op, &mut Vec::new())
    }

    /// 这条操作对应的数据是不是已经落盘了
    fn op_already_applied(&self, op: &WalOp) -> std::io::Result<bool> {
        match op {
            WalOp::Insert { table, row } => self.applied_rows(table, std::slice::from_ref(row)),
            WalOp::InsertBatch { table, rows } => self.applied_rows(table, rows),
            WalOp::ReplaceAll { table, rows } => {
                if self.catalog.lock().unwrap().describe(table).is_none() {
                    return Ok(false);
                }
                let stored = self.with_table(table, |t| t.scan())?;
                Ok(stored == *rows)
            }
            WalOp::DeleteKeys { table, keys } => {
                if keys.is_empty() {
                    return Ok(true);
                }
                if self.catalog.lock().unwrap().describe(table).is_none() {
                    return Ok(false);
                }
                let rows = self.with_table(table, |t| t.scan())?;
                let present = rows.iter().any(|row| {
                    row.get("id")
                        .and_then(scalar_int)
                        .is_some_and(|id| keys.contains(&id))
                });
                Ok(!present)
            }
            WalOp::HideColumn {
                table,
                column,
                schema_version,
            } => {
                let c = self.catalog.lock().unwrap();
                Ok(c.describe(table).is_some_and(|s| {
                    !s.columns.iter().any(|col| &col.name == column)
                        && schema_version.is_none_or(|version| s.schema_version == version)
                }))
            }
            WalOp::CreateTable {
                table, object_id, ..
            } => {
                let catalog = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                match catalog.describe(table) {
                    Some(schema) if object_id.is_some_and(|id| id != schema.object_id) => {
                        Err(std::io::Error::other("WAL catalog object id mismatch"))
                    }
                    Some(_) => Ok(true),
                    None => Ok(false),
                }
            }
            WalOp::DropTable { table } => Ok(!self.table_exists(table)?
                && !self.table_path(table).exists()
                && !self.index_path(table, "id").exists()),
            WalOp::CreateIndex { table, column } => Ok(self.index_exists(table, column)),
            WalOp::DropIndex { table, column } => {
                Ok(!self.index_exists(table, column) && !self.index_path(table, column).exists())
            }
            _ => Ok(false),
        }
    }

    /// 这个列有索引吗
    fn index_exists(&self, table: &str, column: &str) -> bool {
        self.catalog
            .lock()
            .unwrap()
            .describe(table)
            .is_some_and(|s| s.indexes.iter().any(|i| i.column == column))
    }

    /// 这些行是不是都已经在表里
    fn applied_rows(&self, table: &str, rows: &[Row]) -> std::io::Result<bool> {
        if rows.is_empty() {
            return Ok(true);
        }
        if self.catalog.lock().unwrap().describe(table).is_none() {
            return Ok(false);
        }
        let stored = self.with_table(table, |t| t.scan())?;
        Ok(rows.iter().all(|row| stored.iter().any(|one| one == row)))
    }

    /// 启动时重建列统计
    fn rebuild_stats(&self) -> std::io::Result<()> {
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
    fn migrate_data(&self) -> std::io::Result<()> {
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

    /// 建索引前的检查：内置列、未知表列、重复索引
    fn check_create_index(&self, table: &str, column: &str) -> std::io::Result<()> {
        if column == "id" {
            return Err(std::io::Error::new(
                std::io::ErrorKind::AlreadyExists,
                "id is the built-in index and cannot be created twice",
            ));
        }
        let c = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        let Some(schema) = c.describe(table) else {
            return Err(std::io::Error::new(
                std::io::ErrorKind::NotFound,
                format!("unknown table: {}", table),
            ));
        };
        if !schema.columns.iter().any(|c| c.name == column) {
            return Err(std::io::Error::new(
                std::io::ErrorKind::NotFound,
                format!("unknown column: {}", column),
            ));
        }
        if schema.indexes.iter().any(|i| i.column == column) {
            return Err(std::io::Error::new(
                std::io::ErrorKind::AlreadyExists,
                format!("index on column \"{}\" already exists", column),
            ));
        }
        drop(c);
        let columns = [column.to_string()];
        for row in self.with_existing_table(table, |t| t.scan_columns(Some(&columns)))? {
            check_index_key(&row, column, self.cfg.page_size, self.cfg.btree_order)?;
        }
        Ok(())
    }

    /// 建索引文件并登记到 catalog
    fn apply_create_index(&self, table: &str, column: &str) -> std::io::Result<()> {
        let path = self.index_path(table, column);
        let (page_size, order, pool) =
            (self.cfg.page_size, self.cfg.btree_order, self.cfg.pool_size);
        self.with_table(table, |t| {
            t.build_index(column, &path, page_size, order, pool)?;
            t.flush()
        })?;

        let mut c = self.catalog.lock().unwrap();
        c.add_index(table, column)?;
        c.save(self.catalog_path())
    }

    /// 去索引前的检查：内置列、未知表、索引不存在
    fn check_drop_index(&self, table: &str, column: &str) -> std::io::Result<()> {
        if column == "id" {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidInput,
                "id is the built-in index and cannot be dropped",
            ));
        }
        let c = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        let Some(schema) = c.describe(table) else {
            return Err(std::io::Error::new(
                std::io::ErrorKind::NotFound,
                format!("unknown table: {}", table),
            ));
        };
        if !schema.indexes.iter().any(|i| i.column == column) {
            return Err(std::io::Error::new(
                std::io::ErrorKind::NotFound,
                format!("no index on column \"{}\"", column),
            ));
        }
        Ok(())
    }

    /// 摘掉索引定义并删文件；重放时容忍 catalog 里已没有它
    fn apply_drop_index(&self, table: &str, column: &str) -> std::io::Result<()> {
        if self.table_exists(table)? {
            self.with_table(table, |t| {
                t.detach_index(column);
                Ok(())
            })?;
            let mut c = self
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
            if c.describe(table)
                .is_some_and(|s| s.indexes.iter().any(|i| i.column == column))
            {
                c.remove_index(table, column)?;
                c.save(self.catalog_path())?;
            }
        }
        crate::page_wal::remove(&self.index_path(table, column))?;
        Ok(())
    }

    /// 删除列定义并隐藏旧字段，不改写堆页。
    fn drop_column(&self, table: &str, column: &str) -> std::io::Result<()> {
        if column == "id" {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidInput,
                "the built-in id column cannot be dropped",
            ));
        }
        {
            let c = self.catalog.lock().unwrap();
            let Some(schema) = c.describe(table) else {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::NotFound,
                    format!("unknown table: {}", table),
                ));
            };
            if !schema.columns.iter().any(|c| c.name == column) {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::NotFound,
                    format!("unknown column: {}", column),
                ));
            }
        }

        let op = WalOp::HideColumn {
            table: table.to_string(),
            column: column.to_string(),
            schema_version: None,
        };
        self.write_via_wal(op)
    }

    /// 固定目标表版本，与增量登记共用同一提交点
    fn online_compact(&self, table: &str) -> std::io::Result<()> {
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
    fn cleanup_generations(&self) -> std::io::Result<()> {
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
    fn collect_retired(&self) -> std::io::Result<()> {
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
    fn compact_table(&self, table: &str) -> std::io::Result<()> {
        let rows = self.with_existing_table(table, |t| t.scan())?;
        let op = WalOp::Compact {
            table: table.to_string(),
            rows,
        };
        self.write_via_wal(op)
    }

    /// 启动时整理：把还留着隐藏列的表逐张重写
    fn compact_tables(&self) -> std::io::Result<()> {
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

    /// 账号表是否已登记为系统表
    fn account_table_ready(&self) -> std::io::Result<bool> {
        use std::io::{Error, ErrorKind};
        let registered = {
            let c = self
                .catalog
                .lock()
                .map_err(|_| Error::other("catalog lock poisoned"))?;
            match c.describe(IDENTITIES_TABLE) {
                Some(schema) if !schema.system => {
                    return Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "reserved identity table collision",
                    ));
                }
                None if self.table_path(IDENTITIES_TABLE).exists()
                    || self.index_path(IDENTITIES_TABLE, "id").exists() =>
                {
                    return Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "reserved identity file collision",
                    ));
                }
                _ => {}
            }
            c.describe(USERS_TABLE).map(|schema| schema.system)
        };
        match registered {
            Some(true) => Ok(true),
            Some(false) => Err(Error::new(
                ErrorKind::AlreadyExists,
                "reserved account table collision",
            )),
            None => {
                if self.table_path(USERS_TABLE).exists()
                    || self.index_path(USERS_TABLE, "id").exists()
                {
                    Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "reserved account file collision",
                    ))
                } else {
                    Ok(false)
                }
            }
        }
    }

    /// 读取系统初始化状态与检查点 LSN
    fn system_status(&self) -> std::io::Result<Response> {
        let initialized = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
            .describe(USERS_TABLE)
            .is_some_and(|schema| schema.system);
        let last_lsn = self.wal.read_checkpoint()?.unwrap_or(0);
        Ok(Response::System {
            initialized,
            last_lsn,
        })
    }

    /// 读账号表；表没登记或数据文件缺失都算错
    fn load_accounts(&self) -> std::io::Result<Vec<Account>> {
        use std::io::Error;
        if !self.table_path(USERS_TABLE).exists() {
            return Err(Error::other("missing account data"));
        }
        let unified = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?
            .describe(IDENTITIES_TABLE)
            .is_some();
        if unified {
            let credentials = self.with_existing_table(USERS_TABLE, |t| t.scan())?;
            let identities = self.with_existing_table(IDENTITIES_TABLE, |t| t.scan())?;
            return identities
                .into_iter()
                .map(|mut row| {
                    for field in ["can_login", "is_superuser", "enabled"] {
                        if row
                            .get(field)
                            .and_then(serde_json::Value::as_bool)
                            .is_none()
                        {
                            return Err(Error::other("invalid identity attributes"));
                        }
                    }
                    let id = row
                        .get("id")
                        .and_then(serde_json::Value::as_i64)
                        .ok_or_else(|| Error::other("invalid identity record"))?;
                    let credential = credentials
                        .iter()
                        .find(|r| r.get("id").and_then(serde_json::Value::as_i64) == Some(id))
                        .ok_or_else(|| Error::other("missing identity credential"))?;
                    row.insert(
                        "password_hash".into(),
                        credential
                            .get("password_hash")
                            .cloned()
                            .ok_or_else(|| Error::other("invalid identity credential"))?,
                    );
                    decode_account_row(&row)
                })
                .collect();
        }
        let mut accounts: Vec<Account> = self
            .with_existing_table(USERS_TABLE, |t| t.scan())?
            .iter()
            .map(decode_account_row)
            .collect::<std::io::Result<_>>()?;
        for account in accounts.iter_mut() {
            normalize_account(account);
        }
        Ok(accounts)
    }

    /// 引导系统目录：建账号表，空表才补管理员
    fn bootstrap_system(
        &self,
        user: Option<&str>,
        password_hash: Option<&str>,
    ) -> std::io::Result<Vec<Account>> {
        use std::io::Error;
        let _guard = self
            .write_lock
            .lock()
            .map_err(|_| Error::other("write lock poisoned"))?;
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(Error::other("storage recovery required"));
        }
        let initialized = self.account_table_ready()?;
        let mut accounts = if initialized {
            self.load_accounts()?
        } else {
            Vec::new()
        };
        let mut changed = !initialized;
        if let Some(user) = user {
            let name = account_name(user)?;
            // 表里已经有行就不再补人：引导程序只在空表上播种，
            // 免得有人拿 storage 透传绕过账号接口往里塞一个已知口令的账号
            if accounts.is_empty() && !accounts.iter().any(|a| a.user == name) {
                let id = accounts
                    .iter()
                    .map(|a| a.id)
                    .max()
                    .unwrap_or(0)
                    .max(
                        self.catalog
                            .lock()
                            .map_err(|_| Error::other("catalog lock poisoned"))?
                            .identity_high_water,
                    )
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account id exhausted"))?;
                let mut administrator =
                    new_account(id, &name, password_hash.unwrap_or_default().to_string())?;
                administrator.is_superuser = true;
                accounts.push(administrator);
                changed = true;
            }
        }
        if !changed {
            return Ok(accounts);
        }
        for row in account_rows(&accounts)? {
            HeapTable::encode_row(&row, self.cfg.page_size)?;
        }
        let op = WalOp::Accounts {
            accounts: accounts.clone(),
            removed: Vec::new(),
            migrate_roles: false,
        };
        self.group_via_wal(std::slice::from_ref(&op))?;
        Ok(accounts)
    }

    /// 账号读写共享串行持久化边界
    fn accounts_request(&self, request: Request) -> std::io::Result<Vec<Account>> {
        use std::io::{Error, ErrorKind};
        let _guard = self
            .write_lock
            .lock()
            .map_err(|_| Error::other("write lock poisoned"))?;
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(Error::other("storage recovery required"));
        }
        if !self.account_table_ready()? {
            return Err(Error::other(
                "system catalog is not initialized; run csql-bootstrap",
            ));
        }
        let mut accounts = self.load_accounts()?;
        let request = match request {
            Request::CatalogManage { command } => {
                let target = match command.as_ref() {
                    Request::AccountCreate { user, .. }
                    | Request::AccountReset { user, .. }
                    | Request::AccountDrop { user }
                    | Request::IdentityAlter {
                        user,
                        is_superuser: None,
                        system_catalog_manager: None,
                        ..
                    } => Some(account_name(user)?),
                    Request::AccountsList => None,
                    _ => {
                        return Err(Error::other(
                            "superuser required for this catalog operation",
                        ));
                    }
                };
                if accounts.iter().any(|a| {
                    target.as_ref() == Some(&a.user)
                        && (a.is_superuser || a.system_catalog_manager)
                }) {
                    return Err(Error::other(
                        "superuser required to manage privileged identities",
                    ));
                }
                *command
            }
            other => other,
        };
        let mut names = std::collections::HashSet::new();
        let mut ids = std::collections::HashSet::new();
        for account in &mut accounts {
            let name = account_name(&account.user)?;
            if !names.insert(name.clone()) || account.id < 1 || !ids.insert(account.id) {
                return Err(Error::other("invalid or duplicate identity record"));
            }
            if account.identity_version == 0 {
                account.user = name;
            }
        }
        let previous = accounts.clone();
        let migrate_roles = matches!(request, Request::IdentityInitialize { .. });
        if !migrate_roles && !matches!(request, Request::AccountsList) {
            let legacy_exists = self
                .catalog
                .lock()
                .map_err(|_| Error::other("catalog lock poisoned"))?
                .describe("__system_roles")
                .is_some();
            if legacy_exists
                && !self
                    .with_existing_table("__system_roles", |t| t.scan())?
                    .is_empty()
            {
                return Err(Error::other("identity migration required"));
            }
        }
        let had_superuser = accounts
            .iter()
            .any(|a| a.enabled && a.can_login && a.is_superuser);
        match request {
            Request::AccountsList => return Ok(accounts),
            Request::IdentityInitialize { administrator } => {
                for account in &mut accounts {
                    if account.identity_version == 0 {
                        account.is_superuser = account.user == administrator.to_ascii_lowercase();
                        account.identity_version = 1;
                    }
                }
                let legacy_roles = "__system_roles";
                let exists = self
                    .catalog
                    .lock()
                    .map_err(|_| Error::other("catalog lock poisoned"))?
                    .describe(legacy_roles)
                    .is_some();
                if exists {
                    for row in self.with_existing_table(legacy_roles, |t| t.scan())? {
                        let name = account_name(
                            row.get("name")
                                .and_then(serde_json::Value::as_str)
                                .ok_or_else(|| Error::other("invalid legacy role"))?,
                        )?;
                        if accounts.iter().any(|a| a.user == name) {
                            return Err(Error::other(format!("identity name collision: {name}")));
                        }
                        let id = accounts
                            .iter()
                            .map(|a| a.id)
                            .max()
                            .unwrap_or(0)
                            .max(
                                self.catalog
                                    .lock()
                                    .map_err(|_| Error::other("catalog lock poisoned"))?
                                    .identity_high_water,
                            )
                            .checked_add(1)
                            .ok_or_else(|| Error::other("account id exhausted"))?;
                        let mut role = new_account(id, &name, String::new())?;
                        role.can_login = false;
                        accounts.push(role);
                    }
                }
                if !accounts.is_empty() {
                    require_superuser(&accounts)?;
                }
                let schema_ready = {
                    let catalog = self
                        .catalog
                        .lock()
                        .map_err(|_| Error::other("catalog lock poisoned"))?;
                    catalog
                        .describe(IDENTITIES_TABLE)
                        .is_some_and(|schema| schema.columns == identity_columns())
                };
                if schema_ready && previous == accounts {
                    return Ok(accounts);
                }
            }
            Request::AccountCreate {
                user,
                password_hash,
            } => {
                let name = account_name(&user)?;
                if name == "public" {
                    return Err(Error::other("public is reserved for default privileges"));
                }
                if accounts.iter().any(|a| a.user == name) {
                    return Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "account already exists",
                    ));
                }
                let id = accounts
                    .iter()
                    .map(|a| a.id)
                    .max()
                    .unwrap_or(0)
                    .max(
                        self.catalog
                            .lock()
                            .map_err(|_| Error::other("catalog lock poisoned"))?
                            .identity_high_water,
                    )
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account id exhausted"))?;
                accounts.push(new_account(id, &name, password_hash)?);
            }
            Request::RoleCreate { user } => {
                let name = account_name(&user)?;
                if name == "public" {
                    return Err(Error::other("public is reserved for default privileges"));
                }
                if accounts.iter().any(|a| a.user == name) {
                    return Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "identity already exists",
                    ));
                }
                let id = accounts
                    .iter()
                    .map(|a| a.id)
                    .max()
                    .unwrap_or(0)
                    .max(
                        self.catalog
                            .lock()
                            .map_err(|_| Error::other("catalog lock poisoned"))?
                            .identity_high_water,
                    )
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account id exhausted"))?;
                let mut role = new_account(id, &name, String::new())?;
                role.can_login = false;
                accounts.push(role);
            }
            Request::IdentityAlter {
                user,
                can_login,
                is_superuser,
                enabled,
                system_catalog_manager,
            } => {
                let name = account_name(&user)?;
                let account = accounts
                    .iter_mut()
                    .find(|a| a.user == name)
                    .ok_or_else(|| Error::new(ErrorKind::NotFound, "unknown account"))?;
                account.can_login = can_login.unwrap_or(account.can_login);
                account.is_superuser = is_superuser.unwrap_or(account.is_superuser);
                account.enabled = enabled.unwrap_or(account.enabled);
                account.system_catalog_manager =
                    system_catalog_manager.unwrap_or(account.system_catalog_manager);
                account.revision = account
                    .revision
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account revision exhausted"))?;
                if had_superuser {
                    require_superuser(&accounts)?;
                }
            }
            Request::AccountReset {
                user,
                password_hash,
            } => {
                let name = account_name(&user)?;
                validate_account_hash(&password_hash)?;
                let account = accounts
                    .iter_mut()
                    .find(|a| a.user == name)
                    .ok_or_else(|| Error::new(ErrorKind::NotFound, "unknown account"))?;
                account.revision = account
                    .revision
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account revision exhausted"))?;
                account.password_hash = password_hash;
            }
            Request::AccountLogin { user, at } => {
                let name = account_name(&user)?;
                let stamp = at.unwrap_or_else(now_stamp);
                let account = accounts
                    .iter_mut()
                    .find(|a| a.user == name)
                    .ok_or_else(|| Error::new(ErrorKind::NotFound, "unknown account"))?;
                if !account.enabled || !account.can_login {
                    return Err(Error::other("identity cannot login"));
                }
                account.last_login_at = Some(stamp);
            }
            Request::AccountDrop { user } => {
                let name = account_name(&user)?;
                let before = accounts.len();
                accounts.retain(|a| a.user != name);
                if accounts.len() == before {
                    return Err(Error::new(ErrorKind::NotFound, "unknown account"));
                }
                if had_superuser {
                    require_superuser(&accounts)?;
                }
            }
            _ => return Err(Error::other("unexpected account request")),
        }
        for row in account_rows(&accounts)?
            .into_iter()
            .chain(identity_rows(&accounts)?)
        {
            HeapTable::encode_row(&row, self.cfg.page_size)?;
        }
        let removed = previous
            .iter()
            .filter(|old| !accounts.iter().any(|a| a.user == old.user))
            .map(|a| a.user.clone())
            .collect();
        let op = WalOp::Accounts {
            accounts: accounts.clone(),
            removed,
            migrate_roles,
        };
        self.group_via_wal(std::slice::from_ref(&op))?;
        Ok(accounts)
    }

    /// 初始化并校验内置类型目录
    fn bootstrap_types(&self, types: Vec<Row>) -> std::io::Result<Vec<Row>> {
        use std::io::Error;
        let _guard = self
            .write_lock
            .lock()
            .map_err(|_| Error::other("write lock poisoned"))?;
        if !self.account_table_ready()? {
            return Err(Error::other(
                "system catalog is not initialized; run csql-bootstrap",
            ));
        }
        require_superuser(&self.load_accounts()?)?;
        let columns = types_columns();
        let existing = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?
            .describe(TYPES_TABLE)
            .cloned();
        if existing
            .as_ref()
            .is_some_and(|s| !s.system || s.columns != columns)
        {
            return Err(Error::other("reserved type catalog collision"));
        }
        if existing.is_none()
            && (self.table_path(TYPES_TABLE).exists()
                || self.index_path(TYPES_TABLE, "id").exists())
        {
            return Err(Error::other("reserved type file collision"));
        }
        let mut rows = if existing.is_some() {
            self.with_existing_table(TYPES_TABLE, |t| t.scan())?
        } else {
            Vec::new()
        };
        let mut names = std::collections::HashSet::new();
        let mut ids = std::collections::HashSet::new();
        for row in &rows {
            let name = type_definition_name(row)?;
            let id = row
                .get("id")
                .and_then(serde_json::Value::as_i64)
                .ok_or_else(|| Error::other("invalid type id"))?;
            if id < 1 || !ids.insert(id) || !names.insert(name.to_string()) {
                return Err(Error::other("duplicate type catalog record"));
            }
        }
        let original = rows.clone();
        let mut requested = std::collections::HashSet::new();
        for mut definition in types {
            let name = type_definition_name(&definition)?.to_string();
            if definition.len() != 3 || !requested.insert(name.clone()) {
                return Err(Error::other("invalid or duplicate preinstalled type"));
            }
            if let Some(saved) = rows
                .iter()
                .find(|row| row.get("name").and_then(serde_json::Value::as_str) == Some(&name))
            {
                if saved.get("base_type") != definition.get("base_type")
                    || saved.get("parameterized") != definition.get("parameterized")
                {
                    return Err(Error::other(format!(
                        "preinstalled type definition conflict: {name}"
                    )));
                }
            } else {
                let id = rows
                    .iter()
                    .filter_map(|r| r.get("id").and_then(serde_json::Value::as_i64))
                    .max()
                    .unwrap_or(0)
                    .checked_add(1)
                    .ok_or_else(|| Error::other("type id exhausted"))?;
                definition.insert("id".into(), serde_json::json!(id));
                HeapTable::encode_row(&definition, self.cfg.page_size)?;
                rows.push(definition);
            }
        }
        if existing.is_some() && original == rows {
            return Ok(rows);
        }
        let mut ops = Vec::new();
        if existing.is_none() {
            ops.push(WalOp::CreateTable {
                table: TYPES_TABLE.into(),
                columns,
                object_id: None,
            });
        }
        ops.push(WalOp::ReplaceAll {
            table: TYPES_TABLE.into(),
            rows: rows.clone(),
        });
        self.recovery_required.store(true, Ordering::Release);
        self.group_via_wal(&ops)?;
        self.recovery_required.store(false, Ordering::Release);
        Ok(rows)
    }

    /// 一条请求翻成一条响应：先过读/写门再分发
    fn handle_request(&self, req: Request) -> Response {
        // 行锁等待必须在库门之外，提交者才能推进并唤醒等待者。
        if let Request::MvccLock {
            transaction,
            ops,
            reads,
        } = &req
        {
            // 发布期间的临时恢复标记需在持门后复查，等行锁前释放门。
            let result = self
                .gate
                .read()
                .map_err(|_| std::io::Error::other("storage read gate poisoned"))
                .and_then(|_read| self.check_recovery())
                .and_then(|()| self.mvcc.lock(transaction, ops, reads));
            return match result {
                Ok(()) => Response::Ok,
                Err(error) => Response::Error {
                    message: error.to_string(),
                },
            };
        }
        if let Request::MvccRollback { transaction } = &req {
            return match self
                .mvcc
                .finish(transaction)
                .and_then(|()| self.collect_retired())
            {
                Ok(()) => Response::Ok,
                Err(error) => Response::Error {
                    message: error.to_string(),
                },
            };
        }
        if let Request::Compact { table } = &req {
            if !valid_storage_name(table) || blocked_table(table) {
                return Response::Error {
                    message: "reserved system table".into(),
                };
            }
            return match self.online_compact(table) {
                Ok(()) => Response::Ok,
                Err(error) => Response::Error {
                    message: error.to_string(),
                },
            };
        }
        if let Request::ApplyTransaction { ops } | Request::MvccCommit { ops, .. } = &req {
            if !req.valid_columns() {
                return Response::Error {
                    message: "invalid column name".into(),
                };
            }
            let commit = match &req {
                Request::MvccCommit {
                    transaction,
                    checkpoint,
                    ..
                } => Some((transaction.as_str(), checkpoint.as_str())),
                _ => None,
            };
            return match self.apply_transaction(ops, commit) {
                Ok(()) => Response::Ok,
                Err(error) => Response::Error {
                    message: if commit.is_some() {
                        error.to_string()
                    } else {
                        format!("apply_transaction: {error}")
                    },
                },
            };
        }
        if concurrent_read(&req) {
            match self.gate.read() {
                Ok(_read) => self.dispatch(req),
                Err(_) => Response::Error {
                    message: "storage read gate poisoned".into(),
                },
            }
        } else {
            match self.gate.write() {
                Ok(_write) => self.dispatch(req),
                Err(_) => Response::Error {
                    message: "storage write gate poisoned".into(),
                },
            }
        }
    }

    /// 持库门时复查绑定身份、版本和列定义
    fn validate_bound_schema(
        &self,
        table: &str,
        expected: &crate::protocol::BoundSchema,
    ) -> std::io::Result<()> {
        use std::io::Error;
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(Error::other("storage recovery required"));
        }
        if blocked_table(table) {
            return Err(Error::other("reserved system table"));
        }
        let catalog = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?;
        let actual = catalog.describe(table).ok_or_else(|| {
            Error::other(format!("bound query schema changed: {}", expected.table))
        })?;
        match (&expected.database_id, &expected.object_id) {
            (Some(database), Some(object)) => {
                if parse_bound_number(database)? != catalog.database_id
                    || parse_bound_number(object)? != actual.object_id
                {
                    return Err(Error::other(format!(
                        "bound query object changed: {}",
                        expected.table
                    )));
                }
            }
            (None, None) => {}
            _ => return Err(Error::other("incomplete bound object identity")),
        }
        if let Some(version) = &expected.schema_version
            && parse_bound_number(version)? != actual.schema_version
        {
            return Err(Error::other(format!(
                "bound query schema changed: {}",
                expected.table
            )));
        }
        if expected.columns != actual.columns {
            return Err(Error::other(format!(
                "bound query schema changed: {}",
                expected.table
            )));
        }
        Ok(())
    }

    /// 持门后分发一条请求
    fn dispatch(&self, req: Request) -> Response {
        if self.recovery_required.load(Ordering::Acquire) && !matches!(req, Request::Ping) {
            return Response::Error {
                message: "storage recovery required".into(),
            };
        }
        if !req.valid_columns() {
            return Response::Error {
                message: "invalid column name".into(),
            };
        }
        if let Some(table) = req.table() {
            if blocked_table(table) {
                return Response::Error {
                    message: "reserved system table".into(),
                };
            }
            if !valid_storage_name(table) {
                return Response::Error {
                    message: "invalid table name".into(),
                };
            }
        }
        match req {
            Request::ValidateWrite { .. } => Response::Ok,
            Request::BootstrapTypes { types } => match self.bootstrap_types(types) {
                Ok(rows) => Response::Rows { rows },
                Err(e) => Response::Error {
                    message: e.to_string(),
                },
            },
            request @ (Request::AccountsList
            | Request::CatalogManage { .. }
            | Request::AccountCreate { .. }
            | Request::IdentityInitialize { .. }
            | Request::RoleCreate { .. }
            | Request::IdentityAlter { .. }
            | Request::AccountReset { .. }
            | Request::AccountLogin { .. }
            | Request::AccountDrop { .. }) => match self.accounts_request(request) {
                Ok(accounts) => Response::Accounts { accounts },
                Err(e) => Response::Error {
                    message: e.to_string(),
                },
            },
            Request::BootstrapSystem {
                user,
                password_hash,
            } => {
                match self
                    .bootstrap_system(user.as_deref(), password_hash.as_deref())
                    .and_then(|_| self.system_status())
                {
                    Ok(response) => response,
                    Err(e) => Response::Error {
                        message: e.to_string(),
                    },
                }
            }
            Request::SystemStatus => self.system_status().unwrap_or_else(|e| Response::Error {
                message: e.to_string(),
            }),
            Request::Ping => {
                log_debug!(request, "ping");
                Response::Pong
            }

            Request::Scan { table, columns } => {
                log_debug!(request, "scan table={}", table);

                let result = (|| {
                    self.check_columns(&table, columns.as_deref())?;
                    self.with_existing_table(&table, |t| t.scan_columns(columns.as_deref()))
                })();

                match result {
                    Ok(rows) => Response::Rows { rows },
                    Err(e) => {
                        log_warn!(request, "scan {}: {}", table, e);
                        Response::Error {
                            message: format!("scan {}: {}", table, e),
                        }
                    }
                }
            }

            Request::ScanShard {
                table,
                columns,
                shard,
                shards,
                byte_limit,
            } => {
                log_debug!(
                    request,
                    "scan_shard table={} shard={}/{}",
                    table,
                    shard,
                    shards
                );

                let result = (|| {
                    self.check_columns(&table, columns.as_deref())?;
                    self.scan_shard(&table, columns.as_deref(), shard, shards, byte_limit)
                })();

                match result {
                    Ok(rows) => Response::Rows { rows },
                    Err(e) => {
                        log_warn!(request, "scan {} shard {}/{}: {}", table, shard, shards, e);
                        Response::Error {
                            message: format!("scan {}: {}", table, e),
                        }
                    }
                }
            }

            Request::Insert { table, row } => {
                log_debug!(request, "insert table={}", table);
                let tname = table.clone();
                let op = WalOp::Insert { table, row };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "insert {}: {}", tname, e);
                        Response::Error {
                            message: format!("insert {}: {}", tname, e),
                        }
                    }
                }
            }

            Request::InsertBatch { table, rows } => {
                log_debug!(request, "insert_batch table={} rows={}", table, rows.len());
                let tname = table.clone();
                let op = WalOp::InsertBatch { table, rows };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "insert_batch {}: {}", tname, e);
                        Response::Error {
                            message: format!("insert_batch {}: {}", tname, e),
                        }
                    }
                }
            }

            Request::DeleteKeys { table, keys } => {
                log_debug!(request, "delete_keys table={} keys={}", table, keys.len());
                let tname = table.clone();
                let op = WalOp::DeleteKeys { table, keys };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "delete_keys {}: {}", tname, e);
                        Response::Error {
                            message: format!("delete_keys {}: {}", tname, e),
                        }
                    }
                }
            }

            Request::LookupByIndex { table, column, key } => {
                log_debug!(
                    request,
                    "lookup_by_index table={} column={} key={}",
                    table,
                    column,
                    key
                );
                let indexed = match self.with_existing_table(&table, |t| Ok(t.has_index(&column))) {
                    Ok(v) => v,
                    Err(e) => {
                        log_warn!(request, "lookup_by_index {}: {}", table, e);
                        return Response::Error {
                            message: format!("lookup_by_index {}: {}", table, e),
                        };
                    }
                };
                if !indexed {
                    return Response::NoIndex;
                }
                let found = match scalar_int(&key).or_else(|| enum_rank(&key)) {
                    Some(k) => self.with_table(&table, |t| t.get_all_by_column_key(&column, k)),
                    None => match key.as_str() {
                        Some(s) => self.with_table(&table, |t| t.get_all_by_string_key(&column, s)),
                        None => {
                            return Response::Error {
                                message:
                                    "lookup_by_index: key must be a number, string or valid enum"
                                        .into(),
                            };
                        }
                    },
                };
                match found {
                    Ok(rows) => Response::Rows { rows },
                    Err(e) => {
                        log_warn!(request, "lookup_by_index {}: {}", table, e);
                        Response::Error {
                            message: format!("lookup_by_index {}: {}", table, e),
                        }
                    }
                }
            }

            Request::RangeByIndex {
                table,
                column,
                lo,
                lo_inclusive,
                hi,
                hi_inclusive,
            } => {
                log_debug!(request, "range_by_index table={} column={}", table, column);
                let indexed = match self.with_existing_table(&table, |t| Ok(t.has_index(&column))) {
                    Ok(v) => v,
                    Err(e) => {
                        log_warn!(request, "range_by_index {}: {}", table, e);
                        return Response::Error {
                            message: format!("range_by_index {}: {}", table, e),
                        };
                    }
                };
                if !indexed {
                    return Response::NoIndex;
                }
                let lo = lo.as_ref().map(|v| (v, lo_inclusive));
                let hi = hi.as_ref().map(|v| (v, hi_inclusive));
                match self.with_table(&table, |t| t.scan_range(&column, lo, hi)) {
                    Ok(Some(rows)) => Response::Rows { rows },
                    Ok(None) => Response::NoIndex,
                    Err(e) => {
                        log_warn!(request, "range_by_index {}: {}", table, e);
                        Response::Error {
                            message: format!("range_by_index {}: {}", table, e),
                        }
                    }
                }
            }

            Request::ReplaceAll { table, rows } => {
                log_debug!(request, "replace_all table={} rows={}", table, rows.len());
                let tname = table.clone();
                let op = WalOp::ReplaceAll { table, rows };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "replace_all {}: {}", tname, e);
                        Response::Error {
                            message: format!("replace_all {}: {}", tname, e),
                        }
                    }
                }
            }

            Request::ListTables => {
                log_debug!(request, "list_tables");
                match self.list_tables() {
                    Ok(tables) => Response::Tables { tables },
                    Err(e) => {
                        log_warn!(request, "list_tables: {}", e);
                        Response::Error {
                            message: format!("list_tables: {}", e),
                        }
                    }
                }
            }

            Request::ListCatalog => {
                log_debug!(request, "list_catalog");
                let schemas = self.catalog_schemas();
                Response::Catalog { schemas }
            }

            Request::MvccPreview {
                transaction,
                tables,
                changed_only,
            } => {
                let schemas = self
                    .catalog_schemas()
                    .into_iter()
                    .filter(|schema| {
                        tables
                            .as_ref()
                            .is_none_or(|names| names.contains(&schema.table))
                    })
                    .collect::<Vec<_>>();
                let result = self
                    .mvcc
                    .preview(&transaction, schemas.clone(), changed_only)
                    .and_then(|rows| {
                        Ok(Response::DomainSnapshot {
                            schemas,
                            rows,
                            checkpoint: self.domain_checkpoint()?,
                        })
                    });
                match result {
                    Ok(response) => response,
                    Err(error) => Response::Error {
                        message: error.to_string(),
                    },
                }
            }
            Request::MvccRead {
                transaction,
                tables,
                columns,
                slice,
                byte_limit,
            } => match self.mvcc.read(
                byte_limit,
                &transaction,
                &tables,
                &columns,
                slice.as_ref(),
                |name, range, limit, selected| {
                    self.with_existing_table(name, |heap| {
                        heap.snapshot_rows(range, limit, selected, byte_limit)
                    })
                },
            ) {
                Ok((schemas, rows)) => Response::DomainSnapshot {
                    schemas,
                    rows,
                    checkpoint: String::new(),
                },
                Err(error) => Response::Error {
                    message: error.to_string(),
                },
            },
            Request::MvccBegin {
                serializable,
                tables,
                sources,
            } => {
                let result = self.ensure_mvcc().and_then(|()| {
                    let schemas = match sources {
                        Some(names) => self.query_schemas(names)?,
                        None => self.catalog_schemas(),
                    };
                    let checkpoint = self.domain_checkpoint()?;
                    let (transaction, rows, _) = self.mvcc.begin_selected(
                        schemas.clone(),
                        serializable,
                        tables.as_deref(),
                    )?;
                    Ok(Response::MvccSnapshot {
                        transaction,
                        schemas,
                        rows,
                        checkpoint,
                    })
                });
                match result {
                    Ok(response) => response,
                    Err(error) => Response::Error {
                        message: error.to_string(),
                    },
                }
            }
            Request::MvccFinishRead { transaction } => {
                let result = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))
                    .and_then(|catalog| self.mvcc.finish_read(&transaction, &catalog))
                    .and_then(|()| self.collect_retired());
                match result {
                    Ok(()) => Response::Ok,
                    Err(error) => Response::Error {
                        message: error.to_string(),
                    },
                }
            }
            Request::MvccCommit { .. }
            | Request::ApplyTransaction { .. }
            | Request::MvccLock { .. }
            | Request::MvccRollback { .. } => Response::Error {
                message: "transaction request dispatched under storage gate".into(),
            },
            Request::DatabaseSnapshot { checkpoint } => {
                let result = self.domain_checkpoint().and_then(|current| {
                    if checkpoint.as_deref() == Some(current.as_str()) {
                        Ok(Response::SnapshotUnchanged {
                            checkpoint: current,
                        })
                    } else {
                        self.domain_snapshot()
                    }
                });
                match result {
                    Ok(response) => response,
                    Err(error) => Response::Error {
                        message: error.to_string(),
                    },
                }
            }
            Request::SchemaSnapshot { table } => {
                match self.with_existing_table(&table, |heap| {
                    Ok(Response::SchemaSnapshot {
                        rows: heap.scan()?,
                        checkpoint: self.domain_checkpoint()?,
                    })
                }) {
                    Ok(response) => response,
                    Err(error) => Response::Error {
                        message: error.to_string(),
                    },
                }
            }
            Request::DomainSnapshot => match self.domain_snapshot() {
                Ok(response) => response,
                Err(error) => Response::Error {
                    message: error.to_string(),
                },
            },
            Request::AlterDomain {
                table,
                columns,
                checkpoint,
            } => match self.alter_domain(table, columns, &checkpoint) {
                Ok(()) => Response::Ok,
                Err(error) => Response::Error {
                    message: error.to_string(),
                },
            },

            Request::DescribeTable { table } => {
                log_debug!(request, "describe_table table={}", table);
                match self.describe_table(&table) {
                    Ok((cols, count, indexes, stats)) => Response::Schema {
                        schema_version: self
                            .catalog
                            .lock()
                            .unwrap()
                            .describe(&table)
                            .map_or(0, |s| s.schema_version),
                        table,
                        columns: cols,
                        row_count: count,
                        indexes,
                        stats,
                    },
                    Err(e) => {
                        log_warn!(request, "describe_table {}: {}", table, e);
                        Response::Error {
                            message: format!("describe_table {}: {}", table, e),
                        }
                    }
                }
            }

            Request::CreateTable { table, columns } => {
                log_debug!(
                    request,
                    "create_table table={} cols={}",
                    table,
                    columns.len()
                );
                let exists = match self.table_exists(&table) {
                    Ok(exists) => exists,
                    Err(e) => {
                        return Response::Error {
                            message: format!("create_table {}: {}", table, e),
                        };
                    }
                };
                if exists {
                    return Response::Error {
                        message: format!("create_table {}: table already exists", table),
                    };
                }
                let tname = table.clone();
                let op = WalOp::CreateTable {
                    table,
                    columns,
                    object_id: None,
                };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "create_table {}: {}", tname, e);
                        Response::Error {
                            message: format!("create_table {}: {}", tname, e),
                        }
                    }
                }
            }

            Request::DropTable { table } => {
                log_debug!(request, "drop_table table={}", table);
                let exists = match self.table_exists(&table) {
                    Ok(exists) => exists,
                    Err(e) => {
                        return Response::Error {
                            message: format!("drop_table {}: {}", table, e),
                        };
                    }
                };
                if !exists {
                    return Response::Error {
                        message: format!("drop_table {}: unknown table: {}", table, table),
                    };
                }
                let tname = table.clone();
                let op = WalOp::DropTable { table };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "drop_table {}: {}", tname, e);
                        Response::Error {
                            message: format!("drop_table {}: {}", tname, e),
                        }
                    }
                }
            }

            Request::CreateIndex { table, column } => {
                log_debug!(request, "create_index table={} column={}", table, column);
                if let Err(e) = self.check_create_index(&table, &column) {
                    log_warn!(request, "create_index {}({}): {}", table, column, e);
                    return Response::Error {
                        message: format!("create_index {}({}): {}", table, column, e),
                    };
                }
                let tname = table.clone();
                let op = WalOp::CreateIndex { table, column };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "create_index {}: {}", tname, e);
                        Response::Error {
                            message: format!("create_index {}: {}", tname, e),
                        }
                    }
                }
            }

            Request::DropIndex { table, column } => {
                log_debug!(request, "drop_index table={} column={}", table, column);
                if let Err(e) = self.check_drop_index(&table, &column) {
                    log_warn!(request, "drop_index {}({}): {}", table, column, e);
                    return Response::Error {
                        message: format!("drop_index {}({}): {}", table, column, e),
                    };
                }
                let tname = table.clone();
                let op = WalOp::DropIndex { table, column };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "drop_index {}: {}", tname, e);
                        Response::Error {
                            message: format!("drop_index {}: {}", tname, e),
                        }
                    }
                }
            }

            Request::DropColumn { table, column } => {
                log_debug!(request, "drop_column table={} column={}", table, column);
                match self.drop_column(&table, &column) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "drop_column {}({}): {}", table, column, e);
                        Response::Error {
                            message: format!("drop_column {}({}): {}", table, column, e),
                        }
                    }
                }
            }

            Request::Compact { table } => {
                log_debug!(request, "compact table={}", table);
                match self.compact_table(&table) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "compact {}: {}", table, e);
                        Response::Error {
                            message: format!("compact {}: {}", table, e),
                        }
                    }
                }
            }

            Request::ReplaceSchema {
                table,
                columns,
                rows,
                checkpoint,
            } => {
                if let Some(expected) = checkpoint {
                    match self.domain_checkpoint() {
                        Ok(current) if current == expected => {}
                        Ok(_) => {
                            return Response::Error {
                                message: "serialization_failure: schema snapshot changed".into(),
                            };
                        }
                        Err(error) => {
                            return Response::Error {
                                message: error.to_string(),
                            };
                        }
                    }
                }
                log_debug!(
                    request,
                    "replace_schema table={} cols={}",
                    table,
                    columns.len()
                );
                let tname = table.clone();
                let op = WalOp::ReplaceSchema {
                    switch: None,
                    table,
                    columns,
                    rows,
                    schema_version: None,
                };
                match self.write_via_wal(op) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "replace_schema {}: {}", tname, e);
                        Response::Error {
                            message: format!("replace_schema {}: {}", tname, e),
                        }
                    }
                }
            }
        }
    }

    /// 读取业务及领域目录的完整结构
    fn catalog_schemas(&self) -> Vec<TableSchemaWire> {
        let catalog = self.catalog.lock().unwrap();
        catalog
            .all_tables()
            .into_iter()
            .filter(|(name, _)| !blocked_table(name))
            .map(|(name, table)| schema_wire(catalog.database_id, name, table))
            .collect()
    }

    /// 只按名取来源表和嵌套领域，缺表由语义层报告
    fn query_schemas(&self, sources: Vec<String>) -> std::io::Result<Vec<TableSchemaWire>> {
        let catalog = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        let mut names = BTreeSet::new();
        for name in sources {
            if blocked_table(&name) || !names.insert(name.clone()) {
                continue;
            }
            if let Some(table) = catalog.describe(&name) {
                for column in &table.columns {
                    for (domain, _) in domain_layers(&column.ty) {
                        names.insert(format!("__system_domain_{domain}"));
                    }
                }
            }
        }
        Ok(names
            .into_iter()
            .filter_map(|name| {
                catalog
                    .describe(&name)
                    .map(|table| schema_wire(catalog.database_id, &name, table))
            })
            .collect())
    }

    /// 在库读门内返回同一提交点的数据与定义
    fn domain_snapshot(&self) -> std::io::Result<Response> {
        let schemas = self.catalog_schemas();
        let rows = schemas
            .iter()
            .map(|info| {
                self.with_existing_table(&info.table, |heap| heap.scan())
                    .map(|rows| (info.table.clone(), rows))
            })
            .collect::<std::io::Result<Vec<_>>>()?;
        Ok(Response::DomainSnapshot {
            schemas,
            rows,
            checkpoint: self.domain_checkpoint()?,
        })
    }

    /// 将库身份与提交点组成精确校验令牌
    fn domain_checkpoint(&self) -> std::io::Result<String> {
        let database_id = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
            .database_id;
        Ok(format!(
            "{}:{}",
            database_id,
            self.wal.read_checkpoint()?.unwrap_or(0)
        ))
    }

    /// 在库写门内复查快照并通过已有日志发布
    fn alter_domain(
        &self,
        table: String,
        columns: Vec<SchemaColumn>,
        checkpoint: &str,
    ) -> std::io::Result<()> {
        use std::io::Error;
        if self.domain_checkpoint()? != checkpoint {
            return Err(Error::other(
                "serialization_failure: domain snapshot changed",
            ));
        }
        if !table.starts_with("__system_domain_") {
            return Err(Error::other("ALTER DOMAIN requires a domain catalog"));
        }
        {
            let catalog = self
                .catalog
                .lock()
                .map_err(|_| Error::other("catalog lock poisoned"))?;
            let old = catalog
                .describe(&table)
                .ok_or_else(|| Error::other("unknown domain"))?;
            let base = old
                .columns
                .iter()
                .find(|c| c.name == "base")
                .ok_or_else(|| Error::other("invalid domain base"))?;
            let new = columns
                .iter()
                .find(|c| c.name == "base")
                .ok_or_else(|| Error::other("invalid domain base"))?;
            if base.ty != new.ty {
                return Err(Error::other("ALTER DOMAIN cannot change base type"));
            }
        }
        self.write_via_wal(WalOp::ReplaceSchema {
            switch: None,
            table,
            columns,
            rows: Vec::new(),
            schema_version: None,
        })
    }

    /// 列出业务表与授权服务用的三张系统表
    fn list_tables(&self) -> std::io::Result<Vec<String>> {
        let c = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        Ok(c.table_names()
            .into_iter()
            .filter(|t| !blocked_table(t))
            .collect())
    }

    /// 查一张表的 schema
    fn describe_table(&self, table: &str) -> std::io::Result<TableDescription> {
        let c = self.catalog.lock().unwrap();
        if let Some(schema) = c.describe(table) {
            return Ok((
                schema.columns.clone(),
                schema.row_count,
                index_wires(schema),
                stat_wires(schema),
            ));
        }
        drop(c);
        Err(std::io::Error::new(
            std::io::ErrorKind::NotFound,
            format!("unknown table: {}", table),
        ))
    }
}

/// 构造内置类型目录列定义
fn types_columns() -> Vec<SchemaColumn> {
    vec![
        SchemaColumn {
            name: "id".into(),
            ty: "int".into(),
            nullable: false,
            primary_key: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "name".into(),
            ty: "varchar(64)".into(),
            nullable: false,
            unique: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "base_type".into(),
            ty: "varchar(64)".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "parameterized".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
    ]
}

/// 校验类型定义并读取名称
fn type_definition_name(row: &Row) -> std::io::Result<&str> {
    let name = row
        .get("name")
        .and_then(serde_json::Value::as_str)
        .ok_or_else(|| std::io::Error::other("invalid type name"))?;
    let base = row
        .get("base_type")
        .and_then(serde_json::Value::as_str)
        .ok_or_else(|| std::io::Error::other("invalid type definition"))?;
    if name.is_empty()
        || name.len() > 48
        || !name
            .bytes()
            .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'_')
        || base.is_empty()
        || base.len() > 64
        || row
            .get("parameterized")
            .and_then(serde_json::Value::as_bool)
            .is_none()
    {
        return Err(std::io::Error::other("invalid type definition"));
    }
    Ok(name)
}

/// 账号列表转成行
fn account_rows(accounts: &[Account]) -> std::io::Result<Vec<Row>> {
    accounts
        .iter()
        .map(|a| {
            Ok(HashMap::from([
                ("id".into(), serde_json::json!(a.id)),
                (
                    "password_hash".into(),
                    serde_json::Value::String(a.password_hash.clone()),
                ),
            ]))
        })
        .collect()
}

/// 身份元数据转成行
fn identity_rows(accounts: &[Account]) -> std::io::Result<Vec<Row>> {
    accounts
        .iter()
        .map(|a| {
            Ok(HashMap::from([
                ("id".into(), serde_json::json!(a.id)),
                ("user".into(), serde_json::Value::String(a.user.clone())),
                ("can_login".into(), serde_json::json!(a.can_login)),
                ("is_superuser".into(), serde_json::json!(a.is_superuser)),
                (
                    "system_catalog_manager".into(),
                    serde_json::json!(a.system_catalog_manager),
                ),
                ("enabled".into(), serde_json::json!(a.enabled)),
                (
                    "identity_version".into(),
                    serde_json::json!(a.identity_version),
                ),
                (
                    "registered_at".into(),
                    serde_json::Value::String(a.registered_at.clone()),
                ),
                (
                    "last_login_at".into(),
                    match &a.last_login_at {
                        Some(stamp) => serde_json::Value::String(stamp.clone()),
                        None => serde_json::Value::Null,
                    },
                ),
                ("revision".into(), serde_json::json!(a.revision)),
            ]))
        })
        .collect()
}

/// 系统库的账号表结构：引导模块按这份定义建表
fn users_columns() -> Vec<SchemaColumn> {
    vec![
        SchemaColumn {
            name: "id".into(),
            ty: "int".into(),
            nullable: false,
            auto_increment: true,
            primary_key: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "password_hash".into(),
            ty: "varchar(256)".into(),
            nullable: false,
            ..Default::default()
        },
    ]
}

/// 系统身份目录结构
fn identity_columns() -> Vec<SchemaColumn> {
    vec![
        SchemaColumn {
            name: "id".into(),
            ty: "int".into(),
            nullable: false,
            primary_key: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "user".into(),
            ty: "varchar(64)".into(),
            nullable: false,
            unique: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "can_login".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "is_superuser".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "system_catalog_manager".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "enabled".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "identity_version".into(),
            ty: "int".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "registered_at".into(),
            ty: "timestamp".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "last_login_at".into(),
            ty: "timestamp".into(),
            ..Default::default()
        },
        SchemaColumn {
            name: "revision".into(),
            ty: "int".into(),
            nullable: false,
            ..Default::default()
        },
    ]
}

/// 把系统表写进字典
fn declare_system_schema(catalog: &mut Catalog, rows: &[Row]) -> std::io::Result<()> {
    catalog.rebuild_stats(USERS_TABLE, rows)?;
    catalog.set_columns(USERS_TABLE, users_columns())?;
    catalog.rebuild_stats(USERS_TABLE, rows)?;
    catalog.mark_system(USERS_TABLE)?;
    Ok(())
}

/// 读一行账号（兼容老格式）
fn decode_account_row(row: &Row) -> std::io::Result<Account> {
    if let Some(encoded) = row.get("account").and_then(serde_json::Value::as_str) {
        return serde_json::from_str(encoded)
            .map_err(|_| std::io::Error::other("invalid account record"));
    }
    let id = row
        .get("id")
        .and_then(serde_json::Value::as_i64)
        .ok_or_else(|| std::io::Error::other("invalid account record"))?;
    let user = row
        .get("user")
        .and_then(serde_json::Value::as_str)
        .ok_or_else(|| std::io::Error::other("invalid account record"))?;
    let password_hash = row
        .get("password_hash")
        .and_then(serde_json::Value::as_str)
        .ok_or_else(|| std::io::Error::other("invalid account record"))?;
    Ok(Account {
        id,
        user: user.to_string(),
        password_hash: password_hash.to_string(),
        revision: row
            .get("revision")
            .and_then(serde_json::Value::as_u64)
            .unwrap_or(1),
        registered_at: row
            .get("registered_at")
            .and_then(serde_json::Value::as_str)
            .unwrap_or("")
            .to_string(),
        last_login_at: row
            .get("last_login_at")
            .and_then(serde_json::Value::as_str)
            .map(str::to_string),
        can_login: row
            .get("can_login")
            .and_then(serde_json::Value::as_bool)
            .unwrap_or(true),
        is_superuser: row
            .get("is_superuser")
            .and_then(serde_json::Value::as_bool)
            .unwrap_or(false),
        system_catalog_manager: row
            .get("system_catalog_manager")
            .and_then(serde_json::Value::as_bool)
            .unwrap_or(false),
        enabled: row
            .get("enabled")
            .and_then(serde_json::Value::as_bool)
            .unwrap_or(true),
        identity_version: row
            .get("identity_version")
            .and_then(serde_json::Value::as_u64)
            .unwrap_or(0) as u8,
    })
}

/// 老记录没有注册时间就补当前时间
fn normalize_account(account: &mut Account) {
    if account.registered_at.is_empty() {
        account.registered_at = now_stamp();
    }
}

/// 当前 UTC 时间，写法与引擎的 timestamp 一致
fn now_stamp() -> String {
    let seconds = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs() as i64)
        .unwrap_or(0);
    format_timestamp(seconds)
}

/// Unix 秒转时间戳文本
fn format_timestamp(seconds: i64) -> String {
    let days = seconds.div_euclid(86_400);
    let rest = seconds.rem_euclid(86_400);
    let (year, month, day) = civil_from_days(days);
    format!(
        "{:04}-{:02}-{:02} {:02}:{:02}:{:02}",
        year,
        month,
        day,
        rest / 3600,
        (rest % 3600) / 60,
        rest % 60
    )
}

/// 天数 → (年, 月, 日)
fn civil_from_days(days: i64) -> (i64, u32, u32) {
    let z = days + 719_468;
    let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
    let doe = z - era * 146_097;
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let year = yoe + era * 400;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = (doy - (153 * mp + 2) / 5 + 1) as u32;
    let month = if mp < 10 { mp + 3 } else { mp - 9 } as u32;
    (if month <= 2 { year + 1 } else { year }, month, day)
}

/// 规范化并校验账号名
fn account_name(user: &str) -> std::io::Result<String> {
    if user.is_empty()
        || user.len() > 64
        || !user
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || b"_.-".contains(&c))
    {
        return Err(std::io::Error::other("invalid account name"));
    }
    Ok(user.to_ascii_lowercase())
}

/// 校验口令哈希长度，空串表示免密
fn validate_account_hash(hash: &str) -> std::io::Result<()> {
    if hash.len() > 256 {
        return Err(std::io::Error::other("invalid account credential"));
    }
    Ok(())
}

/// 造一条新账号记录
fn new_account(id: i64, user: &str, password_hash: String) -> std::io::Result<Account> {
    validate_account_hash(&password_hash)?;
    Ok(Account {
        id,
        user: account_name(user)?,
        password_hash,
        revision: 1,
        registered_at: now_stamp(),
        last_login_at: None,
        can_login: true,
        is_superuser: false,
        system_catalog_manager: false,
        enabled: true,
        identity_version: 1,
    })
}

/// 保留至少一个启用的登录管理员
fn require_superuser(accounts: &[Account]) -> std::io::Result<()> {
    if accounts
        .iter()
        .any(|a| a.can_login && a.enabled && a.is_superuser)
    {
        Ok(())
    } else {
        Err(std::io::Error::other(
            "the last enabled login superuser cannot be removed",
        ))
    }
}

/// 将目录中的表结构与稳定身份编码为快照结构
fn schema_wire(
    database_id: u64,
    name: &str,
    table: &crate::catalog::TableSchema,
) -> TableSchemaWire {
    TableSchemaWire {
        table: name.to_owned(),
        database_id,
        object_id: table.object_id,
        schema_version: table.schema_version,
        columns: table.columns.clone(),
        row_count: table.row_count,
        indexes: index_wires(table),
        stats: stat_wires(table),
    }
}

/// 一张表的索引定义转线上格式
fn index_wires(schema: &crate::catalog::TableSchema) -> Vec<IndexWire> {
    let mut out = vec![IndexWire {
        column: "id".to_string(),
    }];
    for i in &schema.indexes {
        if i.column != "id" {
            out.push(IndexWire {
                column: i.column.clone(),
            });
        }
    }
    out
}

/// 一张表的列统计 -> 线上格式
fn stat_wires(schema: &crate::catalog::TableSchema) -> Vec<ColumnStatWire> {
    schema
        .stats
        .iter()
        .map(|(name, s)| ColumnStatWire {
            name: name.clone(),
            distinct: s.distinct,
            capped: s.capped,
            lo: s.lo,
            hi: s.hi,
            hist: s.hist.clone(),
        })
        .collect()
}

impl Drop for Server {
    /// 析构时保存数据字典
    fn drop(&mut self) {
        if let Ok(c) = self.catalog.lock() {
            let _ = c.save(self.catalog_path());
        }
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

/// 系统库名：账号表住在这里，其中的表都是系统表。服务启动时只建它一个，
/// 别的库一律要显式建（没有默认工作库）。
const SYSTEM_DATABASE: &str = "system";

/// 老目录里角色与授权表的旧名对照
const LEGACY_TABLE_RENAMES: [(&str, &str); 3] = [
    ("sys_roles", "__system_roles"),
    ("sys_grants", "__system_grants"),
    ("sys_members", "__system_members"),
];

/// 保留库：不能建、不能删。
fn reserved_database(name: &str) -> bool {
    name == SYSTEM_DATABASE
}

/// 每个库拥有独立的目录、字典、句柄和 WAL。
struct Databases {
    root: Config,
    system: Arc<Server>,
    named: Mutex<HashMap<String, Arc<Server>>>,
}

/// 生成候选目录和文件代次的时间标记
fn timestamp() -> std::io::Result<u128> {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|elapsed| elapsed.as_nanos())
        .map_err(std::io::Error::other)
}

impl Databases {
    /// 装载系统库与已有的具名库
    fn new(cfg: Config) -> std::io::Result<Self> {
        finish_system_publish(&cfg.data_dir)?;
        let root = cfg.data_dir.join("databases");
        if root.is_symlink() {
            return Err(std::io::Error::other("invalid database root"));
        }
        std::fs::create_dir_all(&root)?;
        let canonical_root = std::fs::canonicalize(&root)?;
        if canonical_root.parent() != Some(std::fs::canonicalize(&cfg.data_dir)?.as_path()) {
            return Err(std::io::Error::other(
                "database root escapes data directory",
            ));
        }
        let mut directories = Vec::new();
        for entry in std::fs::read_dir(&root)? {
            let entry = entry?;
            let name = entry.file_name().to_string_lossy().to_string();
            if entry.file_type()?.is_dir() && temporary_database(&name) {
                std::fs::remove_dir_all(entry.path())?;
                sync_parent(&entry.path())?;
                continue;
            }
            if entry.file_type()?.is_dir()
                && valid_database(&name)
                && !reserved_database(&name)
                && name == name.to_ascii_lowercase()
            {
                if !entry.path().join("catalog.json").is_file() {
                    if entry.path().join("wal.log").try_exists()?
                        || entry.path().join("mvcc.json").try_exists()?
                    {
                        return Err(std::io::Error::other(format!(
                            "missing database catalog: {name}"
                        )));
                    }
                    continue;
                }
                if std::fs::canonicalize(entry.path())?.parent() != Some(canonical_root.as_path()) {
                    return Err(std::io::Error::other(
                        "database directory escapes database root",
                    ));
                }
                directories.push((name, entry.path()));
            }
        }
        let system_path = cfg.data_dir.join(SYSTEM_DATABASE);
        if !directories.is_empty() && !system_path.join("catalog.json").is_file() {
            return Err(std::io::Error::other(
                "missing system catalog, restore a backup",
            ));
        }
        let system = Arc::new(Self::open(&cfg, system_path)?);
        let mut named = HashMap::new();
        for (name, path) in directories {
            named.insert(name, Arc::new(Self::open(&cfg, path)?));
        }
        {
            let mut catalog = system
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
            let mut ids = HashSet::new();
            if catalog.database_id != 0 {
                ids.insert(catalog.database_id);
            }
            for server in named.values() {
                let id = server
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
                    .database_id;
                if id != 0 && !ids.insert(id) {
                    return Err(std::io::Error::other("duplicate database object id"));
                }
                catalog.object_high_water = catalog.object_high_water.max(id);
            }
            if catalog.database_id == 0 {
                catalog.database_id = catalog.reserve_object_id()?;
            }
            catalog.save(system.catalog_path())?;
        }
        let databases = Self {
            root: cfg,
            system,
            named: Mutex::new(named),
        };
        {
            let named = databases
                .named
                .lock()
                .map_err(|_| std::io::Error::other("database lock poisoned"))?;
            for server in named.values() {
                let mut catalog = server
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                databases.assign_database_id(&mut catalog, server.catalog_path())?;
            }
        }
        Ok(databases)
    }

    /// 为数据库持久化不复用的编号
    fn assign_database_id(&self, catalog: &mut Catalog, path: PathBuf) -> std::io::Result<()> {
        if catalog.database_id == 0 {
            let mut system = self
                .system
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
            let id = system.reserve_object_id()?;
            system.save(self.system.catalog_path())?;
            catalog.database_id = id;
            catalog.object_high_water = catalog.object_high_water.max(id);
            catalog.save(path)?;
        }
        Ok(())
    }

    /// 统一恢复系统库和具名库
    fn open(cfg: &Config, path: PathBuf) -> std::io::Result<Server> {
        let mut config = cfg.clone();
        config.data_dir = path;
        let server = Server::new(config)?;
        server.recover_wal()?;
        server.cleanup_generations()?;
        server.rebuild_stats()?;
        server.migrate_data()?;
        server.compact_tables()?;
        Ok(server)
    }

    /// 库级分发：先处理库管理，再转给选中的库
    fn request(&self, mut value: serde_json::Value) -> std::io::Result<Response> {
        use std::io::Error;
        let method = value
            .get("method")
            .and_then(|v| v.as_str())
            .unwrap_or("")
            .to_string();
        if method == "validate_write" && value.get("schema_guard").is_none() {
            return Err(Error::other("write validation requires a schema guard"));
        }
        let guarded_write = if value.get("schema_guard").is_some() {
            match method.as_str() {
                "scan" | "schema_snapshot" | "scan_shard" | "lookup_by_index"
                | "range_by_index" | "validate_write" => false,
                "create_table" | "insert" | "insert_batch" | "delete_keys" | "replace_all"
                | "replace_schema" | "drop_column" | "drop_table" | "create_index"
                | "drop_index" => true,
                _ => {
                    return Err(Error::other(
                        "schema guard requires a supported table operation",
                    ));
                }
            }
        } else {
            false
        };
        let name = match value.get("database") {
            None => String::new(),
            Some(serde_json::Value::String(s)) => s.to_ascii_lowercase(),
            _ => return Err(Error::other("invalid database name")),
        };
        if !name.is_empty() && !valid_database(&name) {
            return Err(Error::other("invalid database name"));
        }
        let mut named = self
            .named
            .lock()
            .map_err(|_| Error::other("database lock poisoned"))?;
        match method.as_str() {
            "object_acl_read" => {
                drop(named);
                let _gate = self
                    .system
                    .gate
                    .read()
                    .map_err(|_| Error::other("database gate poisoned"))?;
                if self.system.recovery_required.load(Ordering::Acquire) {
                    return Err(Error::other("recovery required"));
                }
                return Ok(Response::Rows {
                    rows: self.system.object_acl_read()?,
                });
            }
            "object_acl_replace" => {
                drop(named);
                let _gate = self
                    .system
                    .gate
                    .write()
                    .map_err(|_| Error::other("database gate poisoned"))?;
                if self.system.recovery_required.load(Ordering::Acquire) {
                    return Err(Error::other("recovery required"));
                }
                let expected = match value.get("expected") {
                    None | Some(serde_json::Value::Null) => None,
                    Some(serde_json::Value::String(value)) => Some(value.as_str()),
                    _ => return Err(Error::other("invalid expected ACL payload")),
                };
                let payload = value
                    .get("payload")
                    .and_then(|value| value.as_str())
                    .ok_or_else(|| Error::other("missing ACL payload"))?;
                self.system.object_acl_replace(expected, payload)?;
                return Ok(Response::Ok);
            }
            "resolve_object" => {
                let server = if name == SYSTEM_DATABASE {
                    &self.system
                } else {
                    named
                        .get(&name)
                        .ok_or_else(|| Error::other("unknown database"))?
                };
                let _gate = server
                    .gate
                    .read()
                    .map_err(|_| Error::other("database gate poisoned"))?;
                if server.recovery_required.load(Ordering::Acquire) {
                    return Err(Error::other("recovery required"));
                }
                let catalog = server
                    .catalog
                    .lock()
                    .map_err(|_| Error::other("catalog lock poisoned"))?;
                let object_id = match value.get("table") {
                    None => None,
                    Some(serde_json::Value::String(table)) if !blocked_table(table) => {
                        let schema = catalog
                            .describe(table)
                            .ok_or_else(|| Error::other("unknown table"))?;
                        if schema.object_id == 0 {
                            return Err(Error::other("missing catalog object id"));
                        }
                        Some(schema.object_id)
                    }
                    _ => return Err(Error::other("invalid object table")),
                };
                return Ok(Response::Object {
                    database_id: catalog.database_id,
                    object_id,
                });
            }
            "all_catalogs" => {
                let servers: Vec<(String, Arc<Server>)> =
                    std::iter::once((SYSTEM_DATABASE.to_string(), Arc::clone(&self.system)))
                        .chain(
                            named
                                .iter()
                                .map(|(name, server)| (name.clone(), Arc::clone(server))),
                        )
                        .collect();
                drop(named);
                let mut schemas = Vec::new();
                for (database, server) in servers {
                    match server.handle_request(Request::ListCatalog) {
                        Response::Catalog { schemas: entries } => {
                            for mut entry in entries {
                                entry.table = format!("{database}.{}", entry.table);
                                schemas.push(entry);
                            }
                        }
                        other => return Ok(other),
                    }
                }
                return Ok(Response::Catalog { schemas });
            }
            "list_databases" => {
                let mut databases: Vec<String> = named.keys().cloned().collect();
                databases.sort();
                databases.push(SYSTEM_DATABASE.into());
                return Ok(Response::Tables { tables: databases });
            }
            "create_database" => {
                if !valid_database(&name) {
                    return Err(Error::other("invalid database name"));
                }
                if reserved_database(&name) || named.contains_key(&name) {
                    return Err(Error::other("database already exists"));
                }
                let root = self.root.data_dir.join("databases");
                let target = root.join(&name);
                if target.try_exists()? || target.is_symlink() {
                    return Err(Error::other("database directory already exists"));
                }
                let staged = root.join(format!(".creating-{name}-{}", timestamp()?));
                std::fs::create_dir(&staged)?;
                let mut catalog = Catalog::default();
                self.assign_database_id(&mut catalog, staged.join("catalog.json"))?;
                let mut cfg = self.root.clone();
                cfg.data_dir = target.clone();
                let server = Arc::new(Server::from_catalog(cfg, catalog)?);
                std::fs::rename(&staged, &target)?;
                named.insert(name, server);
                sync_parent(&target)?;
                return Ok(Response::Ok);
            }
            "drop_database" => {
                if name == SYSTEM_DATABASE {
                    return Err(Error::other("cannot drop the system database"));
                }
                let server = named
                    .get(&name)
                    .ok_or_else(|| Error::other("unknown database"))?;
                if Arc::strong_count(server) != 1 {
                    return Err(Error::other("database is in use"));
                }
                let root = std::fs::canonicalize(self.root.data_dir.join("databases"))?;
                let target = std::fs::canonicalize(&server.cfg.data_dir)?;
                if target != root.join(&name)
                    || server.cfg.data_dir.is_symlink()
                    || !target.join("catalog.json").is_file()
                {
                    return Err(Error::other("invalid database directory"));
                }
                let tombstone = root.join(format!(".dropped-{name}-{}", timestamp()?));
                std::fs::rename(&target, &tombstone)?;
                named.remove(&name);
                sync_parent(&tombstone)?;
                std::fs::remove_dir_all(&tombstone).map_err(|e| {
                    Error::other(format!("database dropped; directory cleanup failed: {e}"))
                })?;
                sync_parent(&tombstone)?;
                return Ok(Response::Ok);
            }
            "use_database" => {
                return if reserved_database(&name) || named.contains_key(&name) {
                    Ok(Response::Ok)
                } else {
                    Err(Error::other("unknown database"))
                };
            }
            _ => {}
        }
        let mut selected = name;
        let qualified = value
            .get("table")
            .and_then(|v| v.as_str())
            .map(str::to_owned);
        if let Some((database, table)) = qualified.as_deref().and_then(|t| t.split_once('.')) {
            if !valid_database(database) {
                return Err(Error::other("invalid database name"));
            }
            selected = database.to_ascii_lowercase();
            value["table"] = serde_json::Value::String(table.to_string());
        }
        let guard: Option<Vec<crate::protocol::BoundSchema>> = value
            .get("schema_guard")
            .map(|guard| serde_json::from_value(guard.clone()).map_err(Error::other))
            .transpose()?;
        let request: Request = serde_json::from_value(value).map_err(Error::other)?;
        let global = matches!(
            request,
            Request::AccountsList
                | Request::CatalogManage { .. }
                | Request::AccountCreate { .. }
                | Request::IdentityInitialize { .. }
                | Request::RoleCreate { .. }
                | Request::IdentityAlter { .. }
                | Request::AccountReset { .. }
                | Request::AccountLogin { .. }
                | Request::AccountDrop { .. }
                | Request::BootstrapSystem { .. }
                | Request::BootstrapTypes { .. }
                | Request::SystemStatus
                | Request::Ping
        );
        if !global && selected.is_empty() {
            return Err(Error::other("no database selected"));
        }
        let server = if global || selected == SYSTEM_DATABASE {
            Arc::clone(&self.system)
        } else {
            Arc::clone(
                named
                    .get(&selected)
                    .ok_or_else(|| Error::other("unknown database"))?,
            )
        };
        if let Some(bindings) = guard {
            let mut servers =
                std::collections::BTreeMap::from([(selected.clone(), Arc::clone(&server))]);
            let mut dependencies = Vec::new();
            for binding in bindings {
                let (database, table) = binding
                    .table
                    .split_once('.')
                    .unwrap_or((&selected, &binding.table));
                let database = database.to_ascii_lowercase();
                if !valid_database(&database) {
                    return Err(Error::other("invalid bound database name"));
                }
                let dependency = if database == SYSTEM_DATABASE {
                    Arc::clone(&self.system)
                } else {
                    Arc::clone(
                        named
                            .get(&database)
                            .ok_or_else(|| Error::other("bound query database changed"))?,
                    )
                };
                servers.insert(database.clone(), dependency);
                dependencies.push((database, table.to_owned(), binding));
            }
            let domain_creation = matches!(request, Request::CreateTable { .. })
                && !dependencies.is_empty()
                && dependencies.iter().all(|(database, table, _)| {
                    database == &selected && table.starts_with("__system_domain_")
                });
            if !domain_creation
                && !dependencies.iter().any(|(database, table, _)| {
                    database == &selected && Some(table.as_str()) == request.table()
                })
            {
                return Err(Error::other("bound table operation has no schema guard"));
            }
            drop(named);
            // 全部库按名称取门；写入目标独占，其他依赖共享。
            let _gates = servers
                .iter()
                .map(|(database, server)| {
                    if guarded_write && database == &selected {
                        server
                            .gate
                            .write()
                            .map(|gate| (None, Some(gate)))
                            .map_err(|_| Error::other("storage write gate poisoned"))
                    } else {
                        server
                            .gate
                            .read()
                            .map(|gate| (Some(gate), None))
                            .map_err(|_| Error::other("storage read gate poisoned"))
                    }
                })
                .collect::<std::io::Result<Vec<_>>>()?;
            for (database, table, binding) in &dependencies {
                servers[database].validate_bound_schema(table, binding)?;
            }
            return Ok(Response::Guarded {
                response: Box::new(server.dispatch(request)),
            });
        }
        drop(named);
        Ok(server.handle_request(request))
    }
}

/// 读取守卫中的精确十进制编号
fn parse_bound_number(value: &str) -> std::io::Result<u64> {
    if value.is_empty() || value.len() > 20 || !value.bytes().all(|c| c.is_ascii_digit()) {
        return Err(std::io::Error::other("invalid bound catalog number"));
    }
    value.parse().map_err(std::io::Error::other)
}

/// 只读表页的请求可与其它读并发，其余独占
fn concurrent_read(req: &Request) -> bool {
    matches!(
        req,
        Request::DomainSnapshot
            | Request::SchemaSnapshot { .. }
            | Request::MvccPreview { .. }
            | Request::MvccRead { .. }
            | Request::MvccFinishRead { .. }
            | Request::DatabaseSnapshot { .. }
            | Request::Scan { .. }
            | Request::ValidateWrite { .. }
            | Request::ScanShard { .. }
            | Request::LookupByIndex { .. }
            | Request::RangeByIndex { .. }
    )
}

/// 只清理符合库名和时间标记规则的暂存目录
fn temporary_database(name: &str) -> bool {
    name.strip_prefix(".creating-")
        .or_else(|| name.strip_prefix(".dropped-"))
        .and_then(|suffix| suffix.rsplit_once('-'))
        .is_some_and(|(db, stamp)| {
            valid_database(db)
                && !reserved_database(db)
                && db == db.to_ascii_lowercase()
                && stamp.len() >= 19
                && stamp.bytes().all(|b| b.is_ascii_digit())
                && stamp.parse::<u128>().is_ok()
        })
}

/// 校验库名是否合法
fn valid_database(name: &str) -> bool {
    let lower = name.to_ascii_lowercase();
    let device = matches!(lower.as_str(), "con" | "prn" | "aux" | "nul")
        || (lower.len() == 4
            && (lower.starts_with("com") || lower.starts_with("lpt"))
            && lower.as_bytes()[3].is_ascii_digit());
    !name.is_empty()
        && name.len() <= 64
        && !device
        && !reserved_table(name)
        && name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
        && name
            .as_bytes()
            .first()
            .is_some_and(|c| c.is_ascii_alphabetic() || *c == b'_')
}

/// 把配置来源打进日志
fn log_config(loaded: &Loaded) {
    match &loaded.config_path {
        Some(p) => log_info!(core, "config file: {}", p.display()),
        None => log_info!(core, "config file: none"),
    }
    for (name, value, origin) in &loaded.origins {
        log_info!(core, "  {:<18} {} [{}]", name, value, origin.describe());
    }
}

/// 获取数据目录的跨进程独占锁
fn lock_data_directory(cfg: &Config) -> std::io::Result<std::fs::File> {
    std::fs::create_dir_all(&cfg.data_dir)?;
    let file = std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(cfg.data_dir.join(".chusql.lock"))?;
    file.try_lock().map_err(|e| {
        std::io::Error::other(format!(
            "data directory is in use; stop all database processes: {e}"
        ))
    })?;
    Ok(file)
}

/// 完成已确认的系统库切换，保留原库备份
fn finish_system_publish(root: &std::path::Path) -> std::io::Result<()> {
    use std::io::Error;
    let marker = root.join(".system-publish");
    if marker.is_symlink() {
        return Err(Error::other("invalid system publication marker"));
    }
    if !marker.try_exists()? {
        return Ok(());
    }
    let (stamp, original): (u128, bool) = serde_json::from_slice(&std::fs::read(&marker)?)?;
    let system = root.join("system");
    let backup = root.join(format!("system-backup-{stamp}"));
    let work = root.join(format!("bootstrap-work-{stamp}"));
    let staged = work.join("system");
    for path in [&system, &backup, &work, &staged] {
        if path.is_symlink() || (path.try_exists()? && !path.is_dir()) {
            return Err(Error::other("invalid system publication directory"));
        }
    }
    if staged.try_exists()? {
        let catalog = staged.join("catalog.json");
        if !catalog.is_file() || Catalog::load(catalog)?.all_tables().is_empty() {
            return Err(Error::other("missing staged system catalog"));
        }
        match (original, system.try_exists()?, backup.try_exists()?) {
            (true, true, false) => {
                std::fs::rename(&system, &backup)?;
                sync_parent(&backup)?;
            }
            (true, false, true) | (false, false, false) => {}
            _ => return Err(Error::other("ambiguous system publication state")),
        }
        std::fs::rename(&staged, &system)?;
        sync_parent(&system)?;
        sync_parent(&staged)?;
    }
    if !system.join("catalog.json").is_file() || backup.try_exists()? != original {
        return Err(Error::other("incomplete system publication"));
    }
    std::fs::remove_file(&marker)?;
    sync_parent(&marker)
}

/// 复制系统目录并拒绝链接文件
fn copy_system_directory(
    source: &std::path::Path,
    target: &std::path::Path,
) -> std::io::Result<()> {
    std::fs::create_dir_all(target)?;
    for entry in std::fs::read_dir(source)? {
        let entry = entry?;
        let ty = entry.file_type()?;
        if ty.is_symlink() {
            return Err(std::io::Error::other(
                "system directory contains a symbolic link",
            ));
        }
        if ty.is_dir() {
            copy_system_directory(&entry.path(), &target.join(entry.file_name()))?;
        } else if ty.is_file() {
            let path = target.join(entry.file_name());
            std::fs::copy(entry.path(), &path)?;
            std::fs::File::open(path)?.sync_all()?;
        } else {
            return Err(std::io::Error::other("unsupported system directory entry"));
        }
    }
    sync_parent(&target.join("catalog.json"))
}

/// 构造可重建的系统表结构
fn maintenance_schemas() -> Vec<(&'static str, Vec<SchemaColumn>)> {
    let text = |name: &str, size: usize| SchemaColumn {
        name: name.into(),
        ty: format!("varchar({size})"),
        ..Default::default()
    };
    vec![
        (USERS_TABLE, users_columns()),
        (IDENTITIES_TABLE, identity_columns()),
        (TYPES_TABLE, types_columns()),
        ("__system_roles", vec![text("name", 64)]),
        (
            "__system_grants",
            vec![text("role", 64), text("privilege", 16), text("object", 128)],
        ),
        (
            "__system_grant_options",
            vec![text("role", 64), text("privilege", 16), text("object", 128)],
        ),
        (
            "__system_members",
            vec![text("role", 64), text("member", 64)],
        ),
    ]
}

/// 验证隔离副本并执行所选恢复策略
fn maintenance_candidate(
    cfg: Config,
    mode: &str,
    user: &str,
    hash: &str,
    types: Vec<Row>,
) -> Result<(), String> {
    if mode == "reset" {
        let seed = Server::new(cfg.clone()).map_err(|e| e.to_string())?;
        seed.bootstrap_system(Some(user), Some(hash))
            .map_err(|e| e.to_string())?;
        seed.bootstrap_types(types.clone())
            .map_err(|e| e.to_string())?;
    }
    let repair = mode == "repair";
    let catalog_path = cfg.data_dir.join("catalog.json");
    let mut schemas = maintenance_schemas();
    if cfg.data_dir.join("__system_object_acl.db").is_file() {
        schemas.push((
            "__system_object_acl",
            vec![
                SchemaColumn {
                    name: "id".into(),
                    ty: "int".into(),
                    ..Default::default()
                },
                SchemaColumn {
                    name: "payload".into(),
                    ty: "str".into(),
                    ..Default::default()
                },
            ],
        ));
    }
    let mut missing_data = Vec::new();
    let mut catalog = match Catalog::load(&catalog_path) {
        Ok(catalog) if !catalog.all_tables().is_empty() => catalog,
        Ok(catalog)
            if std::fs::read_dir(&cfg.data_dir)
                .map_err(|e| e.to_string())?
                .next()
                .is_none() =>
        {
            catalog
        }
        _ if mode == "recover" && !catalog_path.with_extension("recovery.pending").exists() => {
            let mirror = Catalog::load(catalog_path.with_extension("recovery"))
                .map_err(|e| e.to_string())?;
            if mirror.all_tables().is_empty() {
                return Err(
                    "cannot reconstruct system object IDs without a trusted catalog backup".into(),
                );
            }
            mirror
        }
        Err(error) => return Err(error.to_string()),
        _ => return Err("missing or incomplete system catalog".into()),
    };
    for (name, columns) in &schemas {
        let file = cfg.data_dir.join(format!("{name}.db"));
        if let Some(schema) = catalog
            .describe(name)
            .filter(|s| !file.exists() && s.row_count > 0)
        {
            missing_data.push((*name, schema.row_count));
        }
        if repair && !file.exists() && catalog.describe(name).is_none_or(|s| s.row_count != 0) {
            return Err(format!(
                "repair would require initializing or recovering data in {name}"
            ));
        }
        if catalog.describe(name).is_none() {
            catalog
                .create_table(name, columns.clone())
                .map_err(|e| e.to_string())?;
        } else {
            catalog
                .set_columns(name, columns.clone())
                .map_err(|e| e.to_string())?;
        }
        catalog.mark_system(name).map_err(|e| e.to_string())?;
    }
    catalog.save(&catalog_path).map_err(|e| e.to_string())?;
    let server = Server::new(cfg).map_err(|e| e.to_string())?;
    if repair {
        let scan = server.wal.read_all().map_err(|e| e.to_string())?;
        let checkpoint = server
            .wal
            .read_checkpoint()
            .map_err(|e| e.to_string())?
            .unwrap_or(0);
        if !committed_ops(&records_after(&scan.records, checkpoint)).is_empty() {
            return Err("repair would require replaying WAL data".into());
        }
    } else {
        server.recover_wal().map_err(|e| e.to_string())?;
    }
    for (name, _) in &schemas {
        server
            .with_table(name, |t| t.flush())
            .map_err(|e| e.to_string())?;
    }
    if !repair {
        if mode == "recover"
            && server
                .load_accounts()
                .map_err(|e| e.to_string())?
                .is_empty()
            && hash.is_empty()
        {
            return Err(
                "recover requires --password-stdin to initialize a missing administrator".into(),
            );
        }
        server
            .bootstrap_system(Some(user), Some(hash))
            .map_err(|e| e.to_string())?;
        server
            .accounts_request(Request::IdentityInitialize {
                administrator: user.into(),
            })
            .map_err(|e| e.to_string())?;
        server
            .bootstrap_types(types.clone())
            .map_err(|e| e.to_string())?;
    }
    let accounts = server.load_accounts().map_err(|e| e.to_string())?;
    require_superuser(&accounts).map_err(|e| e.to_string())?;
    for (name, expected) in missing_data {
        let rows = server
            .with_existing_table(name, |t| t.scan())
            .map_err(|e| e.to_string())?;
        if (rows.len() as u64) < expected {
            return Err(format!(
                "WAL cannot reconstruct all missing data in {name}; restore a backup or use reset"
            ));
        }
    }
    if repair {
        let saved = server
            .with_existing_table(TYPES_TABLE, |t| t.scan())
            .map_err(|e| e.to_string())?;
        if types.iter().any(|wanted| {
            !saved.iter().any(|row| {
                wanted
                    .iter()
                    .all(|(key, value)| row.get(key) == Some(value))
            })
        }) {
            return Err("repair would require changing preinstalled type data".into());
        }
    }
    for (name, _) in &schemas {
        server
            .with_existing_table(name, |t| t.scan())
            .map_err(|e| e.to_string())?;
    }
    {
        let mut catalog = server.catalog.lock().map_err(|_| "catalog lock poisoned")?;
        catalog.identity_high_water = catalog
            .identity_high_water
            .max(accounts.iter().map(|a| a.id).max().unwrap_or(0));
        catalog
            .save(server.catalog_path())
            .map_err(|e| e.to_string())?;
    }
    server.rebuild_stats().map_err(|e| e.to_string())?;
    server.flush_all_tables().map_err(|e| e.to_string())?;
    Ok(())
}

/// 进程内存储句柄：一个数据目录一份状态，跨线程共享（内部各自加锁）。
pub struct Storage {
    databases: Databases,
    _directory_lock: std::fs::File,
}

impl Storage {
    /// 离线修复或重建系统目录
    pub fn maintenance(config_path: Option<&str>, request: &str) -> Result<String, String> {
        let loaded = config::load(config_path)?;
        let cfg = loaded.config;
        let _lock = lock_data_directory(&cfg).map_err(|e| e.to_string())?;
        finish_system_publish(&cfg.data_dir).map_err(|e| e.to_string())?;
        let input: serde_json::Value = serde_json::from_str(request).map_err(|e| e.to_string())?;
        let mode = input
            .get("mode")
            .and_then(|v| v.as_str())
            .ok_or("missing maintenance mode")?;
        if !["repair", "recover", "reset"].contains(&mode) {
            return Err("invalid maintenance mode".into());
        }
        let user = input.get("user").and_then(|v| v.as_str()).unwrap_or("root");
        let hash = input
            .get("password_hash")
            .and_then(|v| v.as_str())
            .unwrap_or("");
        let types: Vec<Row> =
            serde_json::from_value(input.get("types").cloned().ok_or("missing type manifest")?)
                .map_err(|e| e.to_string())?;
        if types.is_empty() {
            return Err("type manifest must not be empty".into());
        }
        for row in &types {
            type_definition_name(row).map_err(|e| e.to_string())?;
        }
        let stamp = timestamp().map_err(|e| e.to_string())?;
        let system = cfg.data_dir.join("system");
        if system.is_symlink() {
            return Err("system directory cannot be a symbolic link".into());
        }
        let work = cfg.data_dir.join(format!("bootstrap-work-{stamp}"));
        let backup = cfg.data_dir.join(format!("system-backup-{stamp}"));
        let staged = work.join("system");
        std::fs::create_dir(&work).map_err(|e| e.to_string())?;
        std::fs::create_dir(&staged).map_err(|e| e.to_string())?;
        if mode != "reset" && system.exists() {
            copy_system_directory(&system, &staged).map_err(|e| e.to_string())?;
        }
        let mut candidate_cfg = cfg.clone();
        candidate_cfg.data_dir = staged.clone();
        let result = maintenance_candidate(candidate_cfg, mode, user, hash, types);
        if let Err(err) = result {
            return Err(format!(
                "{err}; original system directory was not changed; candidate: {}. Try csql-bootstrap recover or reset",
                work.display()
            ));
        }
        if mode == "repair" && system.exists() {
            for entry in std::fs::read_dir(&system).map_err(|e| e.to_string())? {
                let entry = entry.map_err(|e| e.to_string())?;
                if entry.path().extension().and_then(|s| s.to_str()) == Some("db")
                    && std::fs::read(entry.path()).map_err(|e| e.to_string())?
                        != std::fs::read(staged.join(entry.file_name()))
                            .map_err(|e| e.to_string())?
                {
                    return Err("repair would modify table data; original system directory was not changed. Use recover or reset".into());
                }
            }
        }
        let marker = cfg.data_dir.join(".system-publish");
        let pending = work.join("publish.pending");
        // 同步候选与发布意图后才允许移动原库。
        let publish = || -> std::io::Result<()> {
            sync_parent(&staged.join("catalog.json"))?;
            sync_parent(&staged)?;
            sync_parent(&work)?;
            let file = std::fs::File::create_new(&pending)?;
            serde_json::to_writer(&file, &(stamp, system.try_exists()?))?;
            file.sync_all()?;
            drop(file);
            std::fs::rename(&pending, &marker)?;
            sync_parent(&marker)?;
            finish_system_publish(&cfg.data_dir)
        };
        publish().map_err(|e| {
            format!(
                "system publication failed: {e}, candidate: {}",
                work.display()
            )
        })?;
        serde_json::to_string(&serde_json::json!({"status":"maintenance", "mode":mode, "backup":backup, "candidate":work,
            "message":"System maintenance completed. Business databases were preserved."})).map_err(|e| e.to_string())
    }

    /// 打开数据目录并初始化存储
    pub fn open(config_path: Option<&str>) -> Result<Storage, String> {
        let loaded = config::load(config_path)?;
        let directory_lock = lock_data_directory(&loaded.config).map_err(|e| e.to_string())?;
        log::init();
        log::set_level(loaded.config.log_level);
        log_info!(
            core,
            "chusql-core-storage {} starting",
            env!("CARGO_PKG_VERSION")
        );
        log_config(&loaded);
        let databases = Databases::new(loaded.config).map_err(|e| e.to_string())?;
        Ok(Storage {
            databases,
            _directory_lock: directory_lock,
        })
    }

    /// 一行请求 JSON 换一行响应 JSON
    pub fn request_line(&self, line: &str) -> String {
        let response = match serde_json::from_str::<serde_json::Value>(line) {
            Ok(value) => match self.databases.request(value) {
                Ok(response) => response,
                Err(e) => Response::Error {
                    message: e.to_string(),
                },
            },
            Err(e) => {
                log_warn!(core, "bad request line: {}", e);
                Response::Error {
                    message: format!("parse error: {}", e),
                }
            }
        };
        match serde_json::to_string(&response) {
            Ok(text) => text,
            Err(e) => {
                log_error!(core, "response encode failed: {}", e);
                "{\"status\":\"error\",\"message\":\"response encode failed\"}".to_string()
            }
        }
    }
}

/// 固定预检或复制结束到独占发布之间的窗口
#[cfg(test)]
fn pause_before_publish(slot: &Mutex<Option<Arc<std::sync::Barrier>>>) {
    let barrier = slot.lock().unwrap().take();
    if let Some(barrier) = barrier {
        barrier.wait();
        barrier.wait();
    }
}

#[cfg(test)]
mod migration_tests {
    use super::*;
    use serde_json::json;
    use std::sync::Barrier;

    // 在线迁移测试固定复制与切换之间的并发窗口。

    /// 在每个持久化边界重开两次，核对堆、索引和快照
    #[test]
    fn keyed_commit_recovers_at_each_durable_boundary() -> std::io::Result<()> {
        for stage in 0..=5 {
            let directory = tempfile::tempdir()?;
            let config = Config {
                data_dir: directory.path().into(),
                ..Config::default()
            };
            let server = Server::new(config.clone())?;
            let table = "items".to_owned();
            server.write_via_wal(WalOp::CreateTable {
                table: table.clone(),
                columns: vec![],
                object_id: None,
            })?;
            let original: Vec<Row> = serde_json::from_value(json!([
                {"id":1,"code":1}, {"id":2,"code":2}, {"id":3,"code":3}
            ]))?;
            server.write_via_wal(WalOp::InsertBatch {
                table: table.clone(),
                rows: original.clone(),
            })?;
            server.write_via_wal(WalOp::CreateIndex {
                table: table.clone(),
                column: "code".into(),
            })?;
            let changed: Row = serde_json::from_value(json!({"id":1,"code":7}))?;
            let ops = [
                WalOp::DeleteKeys {
                    table: table.clone(),
                    keys: vec![1, 3],
                },
                WalOp::InsertBatch {
                    table: table.clone(),
                    rows: vec![changed.clone()],
                },
            ];
            let csn = server.wal.append_group(&ops)?;
            server.page_lsn.store(csn, Ordering::Release);
            let mut deleted = Vec::new();
            for op in ops.iter().take(stage) {
                server.apply_op(op, &mut deleted)?;
                server.flush_op_tables(op)?;
            }
            if stage >= 3 {
                server.publish_changed_mvcc(csn, &ops, &deleted)?;
            }
            if stage >= 4 {
                server.wal.write_checkpoint(csn)?;
            }
            if stage >= 5 {
                server.wal.truncate_before(csn)?;
            }
            drop(server);
            let expected = vec![original[1].clone(), changed.clone()];
            for _ in 0..2 {
                let reopened = Server::new(config.clone())?;
                reopened.recover_wal()?;
                reopened.with_existing_table(&table, |heap| {
                    assert_eq!(heap.scan()?, expected, "stage {stage}");
                    assert_eq!(heap.get_by_key(1)?.as_ref(), Some(&changed));
                    assert_eq!(heap.get_by_key(3)?, None);
                    assert!(heap.get_all_by_column_key("code", 1)?.is_empty());
                    assert_eq!(
                        heap.get_all_by_column_key("code", 7)?,
                        std::slice::from_ref(&changed)
                    );
                    Ok(())
                })?;
                let (token, rows, current) =
                    reopened.mvcc.begin(reopened.catalog_schemas(), false)?;
                assert_eq!(current, csn);
                assert_eq!(rows[0].1, expected);
                reopened.mvcc.finish(&token)?;
            }
        }
        Ok(())
    }

    /// 建立可并发写入的测试表
    fn items_server(path: &std::path::Path) -> std::io::Result<Arc<Server>> {
        let server = Arc::new(Server::new(Config {
            data_dir: path.into(),
            ..Config::default()
        })?);
        server.write_via_wal(WalOp::CreateTable {
            table: "items".into(),
            columns: vec![],
            object_id: None,
        })?;
        Ok(server)
    }

    /// 候选写入空间用尽后保留原表和提交点
    #[test]
    fn schema_staging_disk_full_keeps_original() -> std::io::Result<()> {
        let dir = tempfile::tempdir()?;
        let server = items_server(dir.path())?;
        let row: Row = serde_json::from_value(json!({"id":1,"name":"old"}))?;
        server.write_via_wal(WalOp::Insert {
            table: "items".into(),
            row: row.clone(),
        })?;
        let before = server.domain_checkpoint()?;
        let catalog = std::fs::read(server.catalog_path())?;
        let error = server
            .stage_schema("items", |heap| {
                heap.insert_row(&serde_json::from_value(json!({"id":2,"label":"partial"}))?)?;
                Err(std::io::ErrorKind::StorageFull.into())
            })
            .unwrap_err();
        assert_eq!(error.kind(), std::io::ErrorKind::StorageFull);
        assert_eq!(server.domain_checkpoint()?, before);
        assert_eq!(std::fs::read(server.catalog_path())?, catalog);
        assert_eq!(
            server.with_existing_table("items", |heap| heap.scan())?,
            vec![row]
        );
        assert!(!std::fs::read_dir(dir.path())?.any(|e| {
            e.unwrap()
                .file_name()
                .to_string_lossy()
                .starts_with("items.g")
        }));
        Ok(())
    }

    /// 目录改名前后中断均能反复恢复且留存备份
    #[test]
    fn system_publication_resumes_at_each_rename() -> std::io::Result<()> {
        for stage in 0..=2 {
            let dir = tempfile::tempdir()?;
            let root = dir.path();
            let old = root.join("system");
            let backup = root.join("system-backup-42");
            let staged = root.join("bootstrap-work-42/system");
            std::fs::create_dir(&old)?;
            std::fs::write(old.join("sentinel"), b"original")?;
            drop(items_server(&staged)?);
            std::fs::write(root.join(".system-publish"), b"[42,true]")?;
            if stage >= 1 {
                std::fs::rename(&old, &backup)?;
            }
            if stage == 2 {
                std::fs::rename(&staged, &old)?;
            }
            for _ in 0..2 {
                finish_system_publish(root)?;
                assert_eq!(std::fs::read(backup.join("sentinel"))?, b"original");
                assert!(
                    Catalog::load(old.join("catalog.json"))?
                        .describe("items")
                        .is_some()
                );
                assert!(!root.join(".system-publish").exists());
            }
        }
        Ok(())
    }

    /// 发布前拒绝过期提交点或被替换的写集
    #[test]
    fn prepared_commit_rechecks_checkpoint_and_plan() -> std::io::Result<()> {
        for restage in [false, true] {
            let directory = tempfile::tempdir()?;
            let server = items_server(directory.path())?;
            let (token, _, _) = server.mvcc.begin(server.catalog_schemas(), false)?;
            let ops = [StorageOp::Upsert {
                table: "items".into(),
                rows: serde_json::from_value(json!([{"id":1}]))?,
            }];
            server.mvcc.lock(&token, &ops, &[])?;
            let request = Request::MvccCommit {
                transaction: token.clone(),
                checkpoint: server.domain_checkpoint()?,
                ops: Vec::new(),
            };
            let barrier = Arc::new(Barrier::new(2));
            *server.commit_barrier.lock().unwrap() = Some(Arc::clone(&barrier));
            let worker = Arc::clone(&server);
            let commit = std::thread::spawn(move || worker.handle_request(request));
            barrier.wait();
            if restage {
                server.mvcc.lock(&token, &[], &[])?;
            } else {
                server.online_compact("items")?;
            }
            let checkpoint = server.domain_checkpoint()?;
            barrier.wait();
            let response = commit.join().unwrap();
            assert!(
                matches!(response, Response::Error {message} if message.starts_with("serialization_failure:"))
            );
            assert_eq!(checkpoint, server.domain_checkpoint()?);
            assert!(
                server
                    .with_existing_table("items", |h| h.scan())?
                    .is_empty()
            );
            server.mvcc.finish(&token)?;
        }
        Ok(())
    }

    /// 无快照直接写入在竞争后重查唯一键
    #[test]
    fn prepared_insert_rechecks_duplicate_id() -> std::io::Result<()> {
        let directory = tempfile::tempdir()?;
        let server = items_server(directory.path())?;
        let ops = vec![StorageOp::Upsert {
            table: "items".into(),
            rows: serde_json::from_value(json!([{"id":1}]))?,
        }];
        let barrier = Arc::new(Barrier::new(2));
        *server.commit_barrier.lock().unwrap() = Some(Arc::clone(&barrier));
        let worker = Arc::clone(&server);
        let insert =
            std::thread::spawn(move || worker.handle_request(Request::ApplyTransaction { ops }));
        barrier.wait();
        let row: Row = serde_json::from_value(json!({"id":1,"name":"winner"}))?;
        server.write_via_wal(WalOp::Insert {
            table: "items".into(),
            row: row.clone(),
        })?;
        barrier.wait();
        let response = insert.join().unwrap();
        assert!(matches!(response, Response::Error {message} if message.contains(DUPLICATE_ID)));
        assert_eq!(
            server.with_existing_table("items", |h| h.scan())?,
            vec![row]
        );
        server.online_compact("items")
    }

    /// 整表替换保留重复行，结构冲突清理未发布代次
    #[test]
    fn migration_reloads_replacements_and_rejects_schema_changes() -> std::io::Result<()> {
        let directory = tempfile::tempdir()?;
        let server = items_server(directory.path())?;
        server.write_via_wal(WalOp::Insert {
            table: "items".into(),
            row: serde_json::from_value(json!({"name":"old"}))?,
        })?;
        let rows: Vec<Row> =
            serde_json::from_value(json!([{"name":"b"},{"name":"a"},{"name":"b"}]))?;
        for change_schema in [false, true] {
            let original = server.table_path("items");
            let barrier = Arc::new(Barrier::new(2));
            *server.migration_barrier.lock().unwrap() = Some(Arc::clone(&barrier));
            let worker = Arc::clone(&server);
            let migration = std::thread::spawn(move || worker.online_compact("items"));
            barrier.wait();
            assert!(server.online_compact("items").is_err());
            let op = if change_schema {
                WalOp::CreateIndex {
                    table: "items".into(),
                    column: "name".into(),
                }
            } else {
                WalOp::ReplaceAll {
                    table: "items".into(),
                    rows: rows.clone(),
                }
            };
            server.write_via_wal(op)?;
            barrier.wait();
            let result = migration.join().unwrap();
            if change_schema {
                assert!(
                    result
                        .unwrap_err()
                        .to_string()
                        .contains("migration schema changed")
                );
                assert_eq!(original, server.table_path("items"));
                let heaps = std::fs::read_dir(directory.path())?
                    .filter_map(Result::ok)
                    .filter(|entry| entry.path().extension().is_some_and(|ext| ext == "db"))
                    .count();
                assert_eq!(heaps, 1);
            } else {
                result?;
                assert!(!original.exists());
            }
            assert_eq!(server.with_existing_table("items", |h| h.scan())?, rows);
        }
        server.online_compact("items")?;
        assert_eq!(
            server
                .with_existing_table("items", |h| h.get_all_by_string_key("name", "b"))?
                .len(),
            2
        );
        Ok(())
    }

    /// 在影子复制后写入并验证切换与旧快照回收
    #[test]
    fn online_migration_catches_writes_and_defers_old_files() -> std::io::Result<()> {
        let directory = tempfile::tempdir()?;
        let server = items_server(directory.path())?;
        let initial: Vec<Row> = serde_json::from_value(
            json!([{"id":1,"name":"a"},{"id":2,"name":"b"},{"id":3,"name":"c"}]),
        )?;
        server.write_via_wal(WalOp::InsertBatch {
            table: "items".into(),
            rows: initial,
        })?;
        let (token, old, _) = server.mvcc.begin(server.catalog_schemas(), false)?;
        let original = server.table_path("items");
        let barrier = Arc::new(Barrier::new(2));
        *server.migration_barrier.lock().unwrap() = Some(Arc::clone(&barrier));
        let worker = Arc::clone(&server);
        let migration = std::thread::spawn(move || worker.online_compact("items"));
        barrier.wait();
        server.write_via_wal(WalOp::DeleteKeys {
            table: "items".into(),
            keys: vec![1, 2],
        })?;
        let changed: Vec<Row> =
            serde_json::from_value(json!([{"id":1,"name":"changed"},{"id":4,"name":"new"}]))?;
        server.write_via_wal(WalOp::InsertBatch {
            table: "items".into(),
            rows: changed,
        })?;
        let expected = server.with_existing_table("items", |heap| heap.scan())?;
        barrier.wait();
        migration.join().unwrap()?;
        assert_ne!(server.table_path("items"), original);
        assert!(original.exists(), "old snapshot must retain retired files");
        let (_, pinned) = server.mvcc.read(
            None,
            &token,
            &["items".into()],
            &HashMap::new(),
            None,
            |_, _, _, _| unreachable!(),
        )?;
        assert_eq!(pinned, old);
        assert_eq!(
            server.with_existing_table("items", |heap| heap.scan())?,
            expected
        );
        server.mvcc.finish(&token)?;
        server.collect_retired()?;
        assert!(!original.exists());
        let checkpoint = server.wal.read_checkpoint()?.unwrap();
        assert_eq!(server.mvcc.csn()?, checkpoint);
        drop(server);
        let reopened = Server::new(Config {
            data_dir: directory.path().into(),
            ..Config::default()
        })?;
        reopened.recover_wal()?;
        reopened.cleanup_generations()?;
        assert_eq!(
            reopened.with_existing_table("items", |heap| heap.scan())?,
            expected
        );
        Ok(())
    }

    /// 切换各持久化边界中断后只恢复完整代次
    #[test]
    fn committed_migration_recovers_at_each_durable_boundary() -> std::io::Result<()> {
        for stage in 0..=3 {
            let directory = tempfile::tempdir()?;
            let config = Config {
                data_dir: directory.path().into(),
                ..Config::default()
            };
            let server = Server::new(config.clone())?;
            server.write_via_wal(WalOp::CreateTable {
                table: "items".into(),
                columns: vec![],
                object_id: None,
            })?;
            let rows: Vec<Row> = serde_json::from_value(json!([{"id":1,"name":"retained"}]))?;
            server.write_via_wal(WalOp::InsertBatch {
                table: "items".into(),
                rows: rows.clone(),
            })?;
            let target = "f".repeat(32);
            let path = directory.path().join(format!("items.g{target}.db"));
            let mut shadow = HeapTable::open_with_indexes(
                &path,
                &[],
                config.page_size,
                config.btree_order,
                config.pool_size,
            )?;
            shadow.replace_all(&rows)?;
            shadow.flush()?;
            drop(shadow);
            let id = server
                .catalog
                .lock()
                .unwrap()
                .describe("items")
                .unwrap()
                .object_id;
            let switch = WalOp::Migrate {
                table: "items".into(),
                object_id: id,
                source: String::new(),
                target: target.clone(),
            };
            let csn = server.wal.append_group(std::slice::from_ref(&switch))?;
            if stage >= 1 {
                server.apply_op(&switch, &mut Vec::new())?;
            }
            if stage >= 2 {
                server.mvcc.publish_compaction(csn)?;
            }
            if stage >= 3 {
                server.wal.write_checkpoint(csn)?;
            }
            drop(server);
            let recovered = Server::new(config.clone())?;
            recovered.recover_wal()?;
            recovered.cleanup_generations()?;
            assert_eq!(recovered.table_path("items"), path);
            assert_eq!(recovered.mvcc.csn()?, csn);
            assert_eq!(recovered.wal.read_checkpoint()?, Some(csn));
            assert_eq!(
                recovered.with_existing_table("items", |heap| heap.scan())?,
                rows
            );
            assert!(!directory.path().join("items.db").exists());
            drop(recovered);
            let again = Server::new(config)?;
            again.recover_wal()?;
            assert_eq!(
                again.with_existing_table("items", |heap| heap.scan())?,
                rows
            );
        }
        Ok(())
    }

    /// 未完成发布的影子文件在恢复后回收
    #[test]
    fn startup_removes_unpublished_generation_only() -> std::io::Result<()> {
        let directory = tempfile::tempdir()?;
        let server = Server::new(Config {
            data_dir: directory.path().into(),
            ..Config::default()
        })?;
        server.write_via_wal(WalOp::CreateTable {
            table: "items".into(),
            columns: vec![],
            object_id: None,
        })?;
        let orphan = directory
            .path()
            .join(format!("items.g{}.db", "a".repeat(32)));
        std::fs::write(&orphan, b"interrupted copy")?;
        let unrelated = directory.path().join("user.backup");
        std::fs::write(&unrelated, b"keep")?;
        server.cleanup_generations()?;
        assert!(!orphan.exists());
        assert!(unrelated.exists());
        assert!(server.table_path("items").exists());
        Ok(())
    }
}
