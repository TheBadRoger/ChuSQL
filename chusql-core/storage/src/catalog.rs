use std::collections::hash_map::DefaultHasher;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::hash::{Hash, Hasher};
use std::io;
use std::io::Write;
use std::path::Path;

use serde::{Deserialize, Serialize};

use crate::protocol::{Row, SchemaColumn};

// 数据字典：记每张表有哪些列、什么类型、多少行、有哪些索引，以及列级统计。

const STATS_DISTINCT_CAP: u64 = 4096;
const HIST_BUCKETS: usize = 16;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct IndexSchema {
    pub column: String,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ColumnStat {
    pub distinct: u64,
    #[serde(default)]
    pub capped: bool,
    #[serde(default)]
    pub lo: Option<f64>,
    #[serde(default)]
    pub hi: Option<f64>,
    #[serde(default)]
    pub hist: Vec<u64>,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct TableSchema {
    #[serde(default)]
    pub object_id: u64,
    #[serde(default)]
    pub file_generation: String,
    #[serde(default)]
    // 0 表示旧目录尚无可验证的结构版本。
    pub schema_version: u64,
    #[serde(default)]
    pub system: bool,
    pub columns: Vec<SchemaColumn>,
    #[serde(default)]
    pub dropped_columns: BTreeSet<String>,
    #[serde(default)]
    pub compacted: bool,
    #[serde(default)]
    pub row_count: u64,
    #[serde(default)]
    pub indexes: Vec<IndexSchema>,
    #[serde(default)]
    pub stats: BTreeMap<String, ColumnStat>,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Catalog {
    #[serde(default)]
    pub database_id: u64,
    #[serde(default)]
    pub object_high_water: u64,
    #[serde(default)]
    pub identity_high_water: i64,
    tables: BTreeMap<String, TableSchema>,
    #[serde(skip)]
    seen: BTreeMap<String, HashMap<u64, u64>>,
}

impl Catalog {
    /// 从文件读；不存在给空字典
    pub fn load<P: AsRef<Path>>(path: P) -> io::Result<Self> {
        if path.as_ref().is_symlink() {
            return Err(io::Error::other("catalog cannot be a symbolic link"));
        }
        if !path.as_ref().try_exists()? {
            return Ok(Catalog::default());
        }
        let bytes = std::fs::read(path)?;
        if bytes.is_empty() {
            return Ok(Catalog::default());
        }
        let value: serde_json::Value = serde_json::from_slice(&bytes).map_err(io::Error::other)?;
        let counters = ["database_id", "object_high_water", "identity_high_water"];
        let modern = counters.iter().any(|key| value.get(key).is_some());
        let complete = counters.iter().all(|key| value.get(key).is_some());
        let mut catalog: Self = serde_json::from_value(value).map_err(io::Error::other)?;
        if modern
            && (!complete
                || catalog.identity_high_water < 0
                || catalog
                    .tables
                    .values()
                    .any(|s| s.object_id > catalog.object_high_water))
        {
            return Err(io::Error::other(
                "missing or invalid catalog high water mark",
            ));
        }
        if catalog.tables.iter().any(|(table, schema)| {
            !crate::protocol::valid_storage_name(table)
                || schema
                    .indexes
                    .iter()
                    .any(|i| !crate::protocol::valid_storage_name(&i.column))
        }) {
            return Err(io::Error::other("invalid catalog file name"));
        }
        if catalog
            .tables
            .values()
            .any(|schema| !valid_generation(&schema.file_generation))
        {
            return Err(io::Error::other("invalid physical file generation"));
        }
        catalog.upgrade_object_ids()?;
        Ok(catalog)
    }

    /// 补齐旧目录对象编号并校验唯一性
    fn upgrade_object_ids(&mut self) -> io::Result<()> {
        self.object_high_water = self.object_high_water.max(self.database_id);
        let mut ids = BTreeSet::new();
        for schema in self.tables.values() {
            if schema.object_id != 0 && !ids.insert(schema.object_id) {
                return Err(io::Error::other("duplicate catalog object id"));
            }
            self.object_high_water = self.object_high_water.max(schema.object_id);
        }
        for schema in self.tables.values_mut() {
            if schema.object_id == 0 {
                self.object_high_water = self
                    .object_high_water
                    .checked_add(1)
                    .ok_or_else(|| io::Error::other("catalog object id exhausted"))?;
                schema.object_id = self.object_high_water;
            }
        }
        Ok(())
    }

    /// 切换物理文件代次而不改变逻辑结构版本
    pub(crate) fn set_generation(
        &mut self,
        table: &str,
        object: u64,
        source: &str,
        target: &str,
    ) -> io::Result<()> {
        if !valid_generation(target) {
            return Err(io::Error::other("invalid physical file generation"));
        }
        let schema = self
            .tables
            .get_mut(table)
            .ok_or_else(|| io::Error::other("migration table missing"))?;
        if schema.object_id != object
            || (schema.file_generation != source && schema.file_generation != target)
        {
            return Err(io::Error::other(
                "serialization_failure: migration object changed",
            ));
        }
        schema.file_generation = target.to_owned();
        Ok(())
    }

    /// 分配不复用的对象编号
    pub fn reserve_object_id(&mut self) -> io::Result<u64> {
        self.object_high_water = self
            .object_high_water
            .checked_add(1)
            .ok_or_else(|| io::Error::other("catalog object id exhausted"))?;
        Ok(self.object_high_water)
    }

    /// 返回所有表的 (表名, schema)。
    pub fn all_tables(&self) -> Vec<(&str, &TableSchema)> {
        self.tables.iter().map(|(k, v)| (k.as_str(), v)).collect()
    }

    /// 写回文件
    pub fn save<P: AsRef<Path>>(&self, path: P) -> io::Result<()> {
        let bytes = serde_json::to_vec_pretty(self).map_err(io::Error::other)?;
        let path = path.as_ref();
        let pending = path.with_extension("json.pending");
        let mirror = path.with_extension("recovery.pending");
        let system = path.ends_with("system/catalog.json");
        write_pending(&pending, &bytes)?;
        if system {
            write_pending(&mirror, &bytes)?;
            crate::page_wal::sync_parent(path)?;
        }
        std::fs::rename(pending, path)?;
        crate::page_wal::sync_parent(path)?;
        if system {
            std::fs::rename(mirror, path.with_extension("recovery"))?;
            crate::page_wal::sync_parent(path)?;
        }
        Ok(())
    }

    /// 一张表的 schema
    pub fn describe(&self, table: &str) -> Option<&TableSchema> {
        self.tables.get(table)
    }

    /// 记录过的所有表名
    pub fn table_names(&self) -> Vec<String> {
        self.tables.keys().cloned().collect()
    }

    /// 隐式建表也立即分配稳定编号
    fn table_entry(&mut self, table: &str) -> io::Result<&mut TableSchema> {
        if !self.tables.contains_key(table) {
            let object_id = self.reserve_object_id()?;
            self.tables.insert(
                table.to_owned(),
                TableSchema {
                    object_id,
                    ..Default::default()
                },
            );
        }
        self.tables
            .get_mut(table)
            .ok_or_else(|| io::Error::other("missing catalog table"))
    }

    /// 按一行数据补列
    pub fn ensure_columns(&mut self, table: &str, row: &Row) -> io::Result<()> {
        let entry = self.table_entry(table)?;
        add_missing_columns(entry, row)?;
        Ok(())
    }

    /// 建表；已存在报错
    pub fn create_table(&mut self, table: &str, columns: Vec<SchemaColumn>) -> io::Result<()> {
        self.create_table_with_id(table, columns, None)
    }

    /// 按日志中的编号建立表
    pub fn create_table_with_id(
        &mut self,
        table: &str,
        columns: Vec<SchemaColumn>,
        object_id: Option<u64>,
    ) -> io::Result<()> {
        if self.tables.contains_key(table) {
            return Err(io::Error::new(
                io::ErrorKind::AlreadyExists,
                format!("table already exists: {}", table),
            ));
        }
        let object_id = match object_id {
            Some(id) if id == 0 || self.tables.values().any(|schema| schema.object_id == id) => {
                return Err(io::Error::other("invalid catalog object id"));
            }
            Some(id) => {
                self.object_high_water = self.object_high_water.max(id);
                id
            }
            None => self.reserve_object_id()?,
        };
        self.tables.insert(
            table.to_string(),
            TableSchema {
                object_id,
                file_generation: String::new(),
                schema_version: 1,
                system: false,
                columns,
                dropped_columns: BTreeSet::new(),
                compacted: false,
                row_count: 0,
                indexes: Vec::new(),
                stats: BTreeMap::new(),
            },
        );
        Ok(())
    }

    /// 标记内部账号表
    pub fn mark_system(&mut self, table: &str) -> io::Result<()> {
        let entry = self
            .tables
            .get_mut(table)
            .ok_or_else(|| io::Error::other("missing system table"))?;
        entry.system = true;
        Ok(())
    }

    /// 记一次插入，返回列有没有变化
    pub fn record_insert(&mut self, table: &str, row: &Row) -> io::Result<bool> {
        let changed = {
            let entry = self.table_entry(table)?;
            let changed = add_missing_columns(entry, row)?;
            entry.row_count += 1;
            changed
        };
        self.count_values(table, row);
        Ok(changed)
    }

    /// 记一次删除：行数减少 + 更新列统计
    pub fn record_delete(&mut self, table: &str, rows: &[Row]) {
        let Some(entry) = self.tables.get_mut(table) else {
            return;
        };
        entry.row_count = entry.row_count.saturating_sub(rows.len() as u64);
        let seen = self.seen.entry(table.to_string()).or_default();
        for r in rows {
            for (name, v) in r {
                let stat = entry.stats.entry(name.clone()).or_default();
                hist_remove(stat, v);
                if stat.capped {
                    continue;
                }
                let key = fold(name, value_hash(v));
                if let Some(count) = seen.get_mut(&key) {
                    *count = count.saturating_sub(1);
                    if *count == 0 {
                        seen.remove(&key);
                        stat.distinct = stat.distinct.saturating_sub(1);
                    }
                }
            }
        }
        if entry.row_count == 0 {
            seen.clear();
            for stat in entry.stats.values_mut() {
                stat.distinct = 0;
                stat.capped = false;
                stat.lo = None;
                stat.hi = None;
                stat.hist.clear();
            }
        }
    }

    /// 重数一遍统计与行数
    pub fn rebuild_stats(&mut self, table: &str, rows: &[Row]) -> io::Result<bool> {
        self.seen.remove(table);
        {
            let entry = self.table_entry(table)?;
            entry.stats.clear();
            entry.row_count = 0;
            for row in rows {
                for (name, value) in row {
                    if let Some(x) = value.as_f64() {
                        let stat = entry.stats.entry(name.clone()).or_default();
                        stat.lo = Some(stat.lo.map_or(x, |lo| lo.min(x)));
                        stat.hi = Some(stat.hi.map_or(x, |hi| hi.max(x)));
                        if stat.hist.is_empty() {
                            stat.hist = vec![0; HIST_BUCKETS];
                        }
                    }
                }
            }
        }
        let mut changed = false;
        for row in rows {
            changed = self.record_insert(table, row)? || changed;
        }
        Ok(changed)
    }

    /// 这一列第一次见到这个值就加一
    fn count_values(&mut self, table: &str, row: &Row) {
        let entry = self.tables.entry(table.to_string()).or_default();
        let seen = self.seen.entry(table.to_string()).or_default();
        for (name, v) in row {
            let stat = entry.stats.entry(name.clone()).or_default();
            hist_add(stat, v);
            if stat.capped {
                continue;
            }
            let count = seen.entry(fold(name, value_hash(v))).or_insert(0);
            *count += 1;
            if *count == 1 {
                stat.distinct += 1;
                if stat.distinct >= STATS_DISTINCT_CAP {
                    stat.capped = true;
                }
            }
        }
    }

    /// 删表
    pub fn drop_table(&mut self, table: &str) -> io::Result<()> {
        if self.tables.remove(table).is_none() {
            return Err(io::Error::new(
                io::ErrorKind::NotFound,
                format!("unknown table: {}", table),
            ));
        }
        self.seen.remove(table);
        Ok(())
    }

    /// 表改名到指定名字
    pub fn rename_table(&mut self, from: &str, to: &str) -> io::Result<bool> {
        let Some(entry) = self.tables.get(from) else {
            return Ok(false);
        };
        if self.tables.contains_key(to) {
            return Err(io::Error::new(
                io::ErrorKind::AlreadyExists,
                format!("table already exists: {}", to),
            ));
        }
        let version = next_schema_version(entry)?;
        let mut entry = self
            .tables
            .remove(from)
            .ok_or_else(|| io::Error::other("missing rename source"))?;
        entry.schema_version = version;
        self.seen.remove(from);
        self.tables.insert(to.to_string(), entry);
        Ok(true)
    }

    /// ALTER：整列定义换成新的，并清掉二级索引与统计
    pub fn set_columns(&mut self, table: &str, columns: Vec<SchemaColumn>) -> io::Result<()> {
        self.set_columns_version(table, columns, None)
    }

    /// 用日志中的目标版本替换列定义
    pub fn set_columns_version(
        &mut self,
        table: &str,
        columns: Vec<SchemaColumn>,
        version: Option<u64>,
    ) -> io::Result<()> {
        let entry = self.tables.get_mut(table).ok_or_else(|| {
            io::Error::new(io::ErrorKind::NotFound, format!("unknown table: {}", table))
        })?;
        if let Some(version) = version {
            if version == 0 {
                return Err(io::Error::other("invalid WAL schema version"));
            }
            entry.schema_version = version;
        } else if entry.columns != columns {
            entry.schema_version = next_schema_version(entry)?;
        }
        entry.columns = columns;
        entry.dropped_columns.clear();
        entry.indexes.clear();
        entry.stats.clear();
        self.seen.remove(table);
        Ok(())
    }

    /// 老数据的列类型名规范化；返回有没有改动
    pub fn normalize_types(&mut self) -> io::Result<bool> {
        let mut changed = false;
        for entry in self.tables.values_mut() {
            if entry
                .columns
                .iter()
                .any(|column| normalize_type(&column.ty) != column.ty)
            {
                entry.schema_version = next_schema_version(entry)?;
            }
            for column in entry.columns.iter_mut() {
                let fixed = normalize_type(&column.ty);
                if fixed != column.ty {
                    column.ty = fixed;
                    changed = true;
                }
            }
        }
        Ok(changed)
    }

    /// 删一列；之前没有也返回成功（重放幂等）
    pub fn remove_column(&mut self, table: &str, column: &str) -> io::Result<bool> {
        self.remove_column_version(table, column, None)
    }

    /// 用日志目标版本删除列定义
    pub fn remove_column_version(
        &mut self,
        table: &str,
        column: &str,
        version: Option<u64>,
    ) -> io::Result<bool> {
        let entry = self.tables.get_mut(table).ok_or_else(|| {
            io::Error::new(io::ErrorKind::NotFound, format!("unknown table: {}", table))
        })?;
        if let Some(version) = version {
            if version == 0 {
                return Err(io::Error::other("invalid WAL schema version"));
            }
            entry.schema_version = version;
        } else if entry.columns.iter().any(|c| c.name == column) {
            entry.schema_version = next_schema_version(entry)?;
        }
        let had_column = {
            let before = entry.columns.len();
            entry.columns.retain(|c| c.name != column);
            entry.columns.len() != before
        };
        entry.stats.remove(column);
        entry.dropped_columns.insert(column.to_string());
        entry.compacted = false;
        entry.indexes.retain(|i| i.column != column);
        self.seen.remove(table);
        Ok(had_column)
    }

    /// 记住这一版已整理过（隐藏列名要留住）
    pub fn mark_compacted(&mut self, table: &str) -> io::Result<()> {
        let entry = self.tables.get_mut(table).ok_or_else(|| {
            io::Error::new(io::ErrorKind::NotFound, format!("unknown table: {}", table))
        })?;
        entry.compacted = true;
        self.seen.remove(table);
        Ok(())
    }

    /// 这张表还有隐藏列字节吗
    pub fn has_dropped_columns(&self, table: &str) -> bool {
        self.tables
            .get(table)
            .is_some_and(|e| !e.dropped_columns.is_empty())
    }

    /// 还有隐藏列字节待整理的表
    pub fn dropped_tables(&self) -> Vec<String> {
        self.tables
            .iter()
            .filter(|(_, e)| !e.dropped_columns.is_empty() && !e.compacted)
            .map(|(t, _)| t.clone())
            .collect()
    }

    /// 记下一条索引定义
    pub fn add_index(&mut self, table: &str, column: &str) -> io::Result<()> {
        let entry = self.tables.get_mut(table).ok_or_else(|| {
            io::Error::new(io::ErrorKind::NotFound, format!("unknown table: {}", table))
        })?;
        if entry.indexes.iter().any(|i| i.column == column) {
            return Err(io::Error::new(
                io::ErrorKind::AlreadyExists,
                format!("index on column \"{}\" already exists", column),
            ));
        }
        entry.indexes.push(IndexSchema {
            column: column.to_string(),
        });
        Ok(())
    }

    /// 去掉一条索引定义
    pub fn remove_index(&mut self, table: &str, column: &str) -> io::Result<()> {
        let entry = self.tables.get_mut(table).ok_or_else(|| {
            io::Error::new(io::ErrorKind::NotFound, format!("unknown table: {}", table))
        })?;
        match entry.indexes.iter().position(|i| i.column == column) {
            None => Err(io::Error::new(
                io::ErrorKind::NotFound,
                format!("no index on column \"{}\"", column),
            )),
            Some(i) => {
                entry.indexes.remove(i);
                Ok(())
            }
        }
    }
}

/// 把行里"字典还不知道的列"补进来；返回有没有变化
fn add_missing_columns(entry: &mut TableSchema, row: &Row) -> io::Result<bool> {
    let additions: Vec<_> = row
        .iter()
        .filter(|(name, _)| {
            !entry.dropped_columns.contains(*name)
                && !entry.columns.iter().any(|c| &c.name == *name)
        })
        .filter_map(|(name, value)| {
            infer_type(value).map(|ty| SchemaColumn {
                name: name.clone(),
                ty,
                ..Default::default()
            })
        })
        .collect();
    if additions.is_empty() {
        return Ok(false);
    }
    entry.schema_version = next_schema_version(entry)?;
    entry.columns.extend(additions);
    Ok(true)
}

/// 递增结构版本，耗尽时拒绝变更
fn next_schema_version(entry: &TableSchema) -> io::Result<u64> {
    entry
        .schema_version
        .checked_add(1)
        .ok_or_else(|| io::Error::other("catalog schema version exhausted"))
}

/// 由 JSON 值猜列类型
fn infer_type(v: &serde_json::Value) -> Option<String> {
    match v {
        serde_json::Value::Number(_) => Some("int".to_string()),
        serde_json::Value::String(_) => Some("str".to_string()),
        serde_json::Value::Bool(_) => Some("bool".to_string()),
        _ => None,
    }
}

/// 类型别名统一成规范名，参数原样保留
pub fn normalize_type(ty: &str) -> String {
    let trimmed = ty.trim();
    let (base, args) = match trimmed.find('(') {
        Some(i) => (&trimmed[..i], &trimmed[i..]),
        None => (trimmed, ""),
    };
    match base.trim().to_ascii_lowercase().as_str() {
        "integer" => format!("int{args}"),
        "int" => format!("int{args}"),
        "bigint" => format!("bigint{args}"),
        "smallint" => format!("smallint{args}"),
        "str" => format!("str{args}"),
        "text" => format!("str{args}"),
        "varchar" => format!("varchar{args}"),
        "char" => format!("char{args}"),
        "bool" => format!("bool{args}"),
        "boolean" => format!("bool{args}"),
        "float" => format!("float{args}"),
        "real" => format!("float{args}"),
        "double" => format!("double{args}"),
        "decimal" => format!("decimal{args}"),
        "numeric" => format!("decimal{args}"),
        "date" => format!("date{args}"),
        "timestamp" => format!("timestamp{args}"),
        "blob" => format!("blob{args}"),
        _ => trimmed.to_string(),
    }
}

/// 一个值的哈希，统计不同值个数用
fn value_hash(v: &serde_json::Value) -> u64 {
    let mut h = DefaultHasher::new();
    v.to_string().hash(&mut h);
    h.finish()
}

/// 列名与值哈希合成一个哈希
fn fold(column: &str, value_hash: u64) -> u64 {
    let mut h = DefaultHasher::new();
    column.hash(&mut h);
    value_hash.hash(&mut h);
    h.finish()
}

/// 值落在第几个桶；区间退化时都算第 0 桶
fn hist_index(lo: f64, hi: f64, v: f64) -> usize {
    if hi <= lo {
        return 0;
    }
    let scaled = ((v - lo) / (hi - lo) * HIST_BUCKETS as f64).floor();
    scaled.clamp(0.0, (HIST_BUCKETS - 1) as f64) as usize
}

/// 区间拓宽时把旧桶按中点并进来，只保总量
fn hist_merge(old: &[u64], old_lo: f64, old_hi: f64, new_lo: f64, new_hi: f64) -> Vec<u64> {
    let mut out = vec![0u64; HIST_BUCKETS];
    for (i, count) in old.iter().enumerate() {
        if *count == 0 {
            continue;
        }
        let mid = if old_hi > old_lo {
            old_lo + (old_hi - old_lo) * (i as f64 + 0.5) / old.len() as f64
        } else {
            old_lo
        };
        out[hist_index(new_lo, new_hi, mid)] += *count;
    }
    out
}

/// 把一个值并进直方图；值跑出区间就拓宽区间
fn hist_add(stat: &mut ColumnStat, v: &serde_json::Value) {
    let Some(x) = v.as_f64() else { return };
    match (stat.lo, stat.hi) {
        (Some(lo), Some(hi)) if stat.hist.len() == HIST_BUCKETS => {
            if x < lo || x > hi {
                let (nlo, nhi) = (lo.min(x), hi.max(x));
                stat.hist = hist_merge(&stat.hist, lo, hi, nlo, nhi);
                stat.lo = Some(nlo);
                stat.hi = Some(nhi);
            }
            let index = hist_index(stat.lo.unwrap_or(x), stat.hi.unwrap_or(x), x);
            stat.hist[index] += 1;
        }
        _ => {
            stat.lo = Some(x);
            stat.hi = Some(x);
            stat.hist = vec![0u64; HIST_BUCKETS];
            stat.hist[0] = 1;
        }
    }
}

/// 从直方图里减掉一个值；值在区间外就不动
fn hist_remove(stat: &mut ColumnStat, v: &serde_json::Value) {
    let Some(x) = v.as_f64() else { return };
    let (Some(lo), Some(hi)) = (stat.lo, stat.hi) else {
        return;
    };
    if x < lo || x > hi || stat.hist.len() != HIST_BUCKETS {
        return;
    }
    let index = hist_index(lo, hi, x);
    if let Some(bucket) = (0..stat.hist.len())
        .filter(|&i| stat.hist[i] > 0)
        .min_by_key(|&i| i.abs_diff(index))
    {
        stat.hist[bucket] -= 1;
    }
}

/// 文件代次仅允许空值或固定长度十六进制
pub(crate) fn valid_generation(value: &str) -> bool {
    value.is_empty() || (value.len() == 32 && value.bytes().all(|byte| byte.is_ascii_hexdigit()))
}

/// 写出并同步候选目录文件
fn write_pending(path: &Path, bytes: &[u8]) -> io::Result<()> {
    if path.is_symlink() {
        return Err(io::Error::other(
            "catalog temporary file cannot be a symbolic link",
        ));
    }
    let mut file = std::fs::File::create(path)?;
    file.write_all(bytes)?;
    file.sync_all()
}
