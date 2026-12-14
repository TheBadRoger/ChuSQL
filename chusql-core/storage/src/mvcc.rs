use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};
use std::fs::{File, OpenOptions};
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Condvar, Mutex};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use serde::{Deserialize, Serialize};

use crate::catalog::Catalog;
use crate::heap::{KeyRange, charge_row, row_key, scalar_int};
use crate::protocol::{Row, SnapshotRange, SnapshotSlice, StorageOp, TableSchemaWire};

// 持久化行版本、快照引用与事务行锁；等待锁时释放状态互斥量。

const LOCK_TIMEOUT: Duration = Duration::from_secs(5);

type TableRows = Vec<(String, Vec<Row>)>;

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
struct Version {
    begin: u64,
    end: Option<u64>,
    value_begin: u64,
    order: u64,
    row: Row,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
struct History {
    schema: TableSchemaWire,
    changed: u64,
    live: bool,
    rows: BTreeMap<u64, Vec<Version>>,
    #[serde(skip)]
    ids: HashMap<i64, Option<u64>>,
    #[serde(skip)]
    tail: u64,
}

/// 在线整理只持有目标表的不可变版本。
pub(crate) struct TableSnapshot {
    history: Arc<History>,
    pub(crate) csn: u64,
}

impl TableSnapshot {
    /// 按快照行序借用数据，复制期间不持状态锁
    pub(crate) fn rows(&self) -> impl Iterator<Item = &Row> {
        visible(&self.history, self.csn)
            .into_iter()
            .map(|(_, version)| &version.row)
    }
}

impl History {
    /// 从活动版本重建整数键映射，重复键标为不可直达
    fn rebuild_ids(&mut self) {
        self.ids.clear();
        self.tail = 0;
        for (&id, chain) in &self.rows {
            if let Some(v) = chain.last().filter(|v| v.end.is_none()) {
                self.tail = self.tail.max(v.order);
                if let Some(key) = v.row.get("id").and_then(scalar_int) {
                    self.ids
                        .entry(key)
                        .and_modify(|slot| *slot = None)
                        .or_insert(Some(id));
                }
            }
        }
    }

    /// 按稳定行号取事务可见的旧版本
    fn version(&self, id: u64, snapshot: u64) -> Option<&Version> {
        self.rows
            .get(&id)?
            .iter()
            .rev()
            .find(|v| v.begin <= snapshot && v.end.is_none_or(|end| snapshot < end))
    }
}

#[derive(Clone, Debug, Serialize, Deserialize)]
struct Durable {
    format: u32,
    csn: u64,
    next_row: u64,
    tables: BTreeMap<u64, Arc<History>>,
}

#[derive(Serialize, Deserialize)]
struct TableDelta {
    schema: TableSchemaWire,
    changed: u64,
    live: bool,
    rows: BTreeMap<u64, Vec<Version>>,
    removed: Vec<u64>,
}

#[derive(Serialize, Deserialize)]
struct Delta {
    format: u32,
    csn: u64,
    next_row: u64,
    oldest: u64,
    tables: BTreeMap<u64, TableDelta>,
    removed: Vec<u64>,
}

/// 检测增量记录的完整内容损坏
fn checksum(bytes: &[u8]) -> u64 {
    bytes.iter().fold(0xcbf29ce484222325, |value, byte| {
        (value ^ u64::from(*byte)).wrapping_mul(0x100000001b3)
    })
}

/// 按同一回收边界删除过期版本及退役表
fn prune_durable(durable: &mut Durable, oldest: u64) {
    for history in durable.tables.values_mut() {
        if history
            .rows
            .values()
            .any(|chain| chain.iter().any(|v| v.end.is_some_and(|end| end <= oldest)))
        {
            Arc::make_mut(history).rows.retain(|_, chain| {
                chain.retain(|v| v.end.is_none_or(|end| end > oldest));
                !chain.is_empty()
            });
        }
    }
    durable
        .tables
        .retain(|_, history| history.live || !history.rows.is_empty());
}

/// 重放已同步增量，丢弃末尾未完整写入的记录
fn replay_deltas(path: &Path, durable: &mut Durable) -> io::Result<()> {
    let bytes = match std::fs::read(path) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(()),
        Err(error) => return Err(error),
    };
    let base = durable.csn;
    let mut complete = 0;
    for line in bytes.split_inclusive(|byte| *byte == b'\n') {
        if line.last() != Some(&b'\n') {
            break;
        }
        let body = line
            .get(17..line.len() - 1)
            .ok_or_else(|| io::Error::other("invalid MVCC delta frame"))?;
        let expected = std::str::from_utf8(&line[..16])
            .ok()
            .and_then(|text| u64::from_str_radix(text, 16).ok());
        if line[16] != b' ' || expected != Some(checksum(body)) {
            return Err(io::Error::other("invalid MVCC delta checksum"));
        }
        let delta: Delta = serde_json::from_slice(body).map_err(io::Error::other)?;
        if delta.format != 1 || delta.oldest > delta.csn {
            return Err(io::Error::other("invalid MVCC delta version"));
        }
        if delta.csn > base {
            if delta.csn < durable.csn || delta.next_row < durable.next_row {
                return Err(io::Error::other("MVCC delta moved backwards"));
            }
            for id in delta.removed {
                durable.tables.remove(&id);
            }
            for (id, update) in delta.tables {
                let history = durable.tables.entry(id).or_insert_with(|| {
                    Arc::new(History {
                        schema: update.schema.clone(),
                        changed: update.changed,
                        live: update.live,
                        rows: BTreeMap::new(),
                        ids: HashMap::new(),
                        tail: 0,
                    })
                });
                let history = Arc::make_mut(history);
                history.schema = update.schema;
                history.changed = update.changed;
                history.live = update.live;
                for id in update.removed {
                    history.rows.remove(&id);
                }
                history.rows.extend(update.rows);
            }
            durable.csn = delta.csn;
            durable.next_row = delta.next_row;
            prune_durable(durable, delta.oldest);
        }
        complete += line.len();
    }
    if complete != bytes.len() {
        let file = OpenOptions::new().write(true).open(path)?;
        file.set_len(complete as u64)?;
        file.sync_all()?;
    }
    Ok(())
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Key {
    Table(u64),
    Row(u64, u64),
    Unique(u64, String, Vec<u8>),
}

struct Transaction {
    snapshot: u64,
    schemas: Vec<TableSchemaWire>,
    serializable: bool,
    reads: BTreeSet<u64>,
    held: BTreeMap<Key, bool>,
    waiting: HashSet<String>,
    aborted: Option<String>,
    plan: Vec<Change>,
    preview: Option<(u64, Arc<[StorageOp]>)>,
}

struct State {
    durable: Durable,
    transactions: HashMap<String, Transaction>,
    next_transaction: u64,
    pruned_through: u64,
    pending_prune: Option<BTreeSet<(u64, u64)>>,
}

pub(crate) struct Mvcc {
    path: PathBuf,
    nonce: String,
    state: Mutex<State>,
    changed: Condvar,
}

/// 增量提交只回收改动链，整表发布后保留完整回收
fn prune_state(state: &mut State, oldest: u64) {
    if state.pruned_through == oldest {
        return;
    }
    if let Some(pending) = &mut state.pending_prune {
        pending.retain(|&(table, id)| {
            let Some(history) = state.durable.tables.get_mut(&table) else {
                return false;
            };
            let history = Arc::make_mut(history);
            let Some(chain) = history.rows.get_mut(&id) else {
                return false;
            };
            chain.retain(|v| v.end.is_none_or(|end| end > oldest));
            if chain.is_empty() {
                history.rows.remove(&id);
                false
            } else {
                chain.iter().any(|v| v.end.is_some())
            }
        });
    } else {
        prune_durable(&mut state.durable, oldest);
        if oldest == state.durable.csn {
            state.pending_prune = Some(BTreeSet::new());
        }
    }
    state.pruned_through = oldest;
}

/// 按版本可见性筛选，不提前分配行数组
fn versions(history: &History, csn: u64) -> impl Iterator<Item = (u64, &Version)> {
    history.rows.iter().filter_map(move |(&id, chain)| {
        chain
            .iter()
            .rev()
            .find(|v| v.begin <= csn && v.end.is_none_or(|end| csn < end))
            .map(|v| (id, v))
    })
}

/// 只选出快照可见且按逻辑行序排列的版本
fn visible(history: &History, csn: u64) -> Vec<(u64, &Version)> {
    let mut rows: Vec<_> = versions(history, csn).collect();
    rows.sort_by_key(|(id, version)| (version.order, *id));
    rows
}

/// 规范化标量唯一值，保持整值浮点等键
fn unique_key(row: &Row, column: &str) -> Option<Vec<u8>> {
    let value = row.get(column)?;
    if value.is_null() {
        return None;
    }
    if let Some(key) = row_key(row, column) {
        return Some(key);
    }
    match value {
        serde_json::Value::Bool(value) => Some(vec![b'b', u8::from(*value)]),
        serde_json::Value::Number(value) => value
            .as_f64()
            .map(|n| [vec![b'f'], n.to_bits().to_be_bytes().to_vec()].concat()),
        _ => None,
    }
}

#[derive(PartialEq, Eq, Hash)]
enum MatchKey<'a> {
    Id(Vec<u8>),
    Contents(Vec<(&'a String, &'a serde_json::Value)>),
}

/// 无业务键时按列名排序，以完整行判等
fn match_key(row: &Row) -> MatchKey<'_> {
    if let Some(key) = unique_key(row, "id") {
        return MatchKey::Id(key);
    }
    let mut fields: Vec<_> = row.iter().collect();
    fields.sort_unstable_by_key(|(name, _)| *name);
    MatchKey::Contents(fields)
}

/// 按原行序消耗候选，重复行各匹配一次
fn match_positions<'a>(old: impl Iterator<Item = &'a Row>, rows: &'a [Row]) -> Vec<Option<usize>> {
    let mut positions: HashMap<_, VecDeque<_>> = HashMap::new();
    for (position, row) in old.enumerate() {
        positions
            .entry(match_key(row))
            .or_default()
            .push_back(position);
    }
    rows.iter()
        .map(|row| {
            positions
                .get_mut(&match_key(row))
                .and_then(VecDeque::pop_front)
        })
        .collect()
}

struct Change {
    table: u64,
    removed: BTreeSet<u64>,
    appended: Vec<Row>,
}

/// 单键删除或原键更新直接定位快照行
fn point_change(state: &State, tx: &Transaction, ops: &[StorageOp]) -> Option<Change> {
    let (name, ids, rows) = match ops {
        [StorageOp::Delete { table, ids }] => (table, ids, &[][..]),
        [
            StorageOp::Delete { table, ids },
            StorageOp::Upsert {
                table: target,
                rows,
            },
        ] if table == target && rows.len() == 1 => (table, ids, rows.as_slice()),
        _ => return None,
    };
    let [key] = ids.as_slice() else { return None };
    let schema = tx.schemas.iter().find(|s| s.table == *name)?;
    let table = schema.object_id;
    let history = state.durable.tables.get(&table)?;
    if tx.snapshot < history.changed {
        return None;
    }
    let id = (*history.ids.get(key)?)?;
    let old = history.version(id, tx.snapshot)?;
    if let [row] = rows
        && (row.get("id")?.as_i64()? != *key || row == &old.row)
    {
        return None;
    }
    Some(Change {
        table,
        removed: BTreeSet::from([id]),
        appended: rows.to_vec(),
    })
}

/// 将事务最终行集映射到快照中的稳定行编号
fn plans(state: &State, token: &str, ops: &[StorageOp]) -> io::Result<Vec<Change>> {
    let tx = state
        .transactions
        .get(token)
        .ok_or_else(|| io::Error::other("transaction no longer exists"))?;
    if let Some(change) = point_change(state, tx, ops) {
        return Ok(vec![change]);
    }
    let mut edited: BTreeMap<u64, Vec<Row>> = BTreeMap::new();
    for op in ops {
        let name = match op {
            StorageOp::Upsert { table, .. }
            | StorageOp::Delete { table, .. }
            | StorageOp::Replace { table, .. } => table,
        };
        let schema = tx
            .schemas
            .iter()
            .find(|schema| schema.table == *name)
            .ok_or_else(|| io::Error::other("unknown transaction table"))?;
        let history =
            state.durable.tables.get(&schema.object_id).ok_or_else(|| {
                io::Error::other("serialization_failure: transaction table removed")
            })?;
        let rows = edited.entry(schema.object_id).or_insert_with(|| {
            if matches!(op, StorageOp::Replace { .. }) {
                return Vec::new();
            }
            visible(history, tx.snapshot)
                .into_iter()
                .map(|(_, v)| v.row.clone())
                .collect()
        });
        match op {
            StorageOp::Replace { rows: incoming, .. } => *rows = incoming.clone(),
            StorageOp::Upsert { rows: incoming, .. } => rows.extend(incoming.iter().cloned()),
            StorageOp::Delete { ids, .. } => {
                let mut keys: HashSet<_> = ids.iter().copied().collect();
                rows.retain(|row| {
                    !row.get("id")
                        .and_then(scalar_int)
                        .is_some_and(|key| keys.remove(&key))
                });
            }
        }
    }
    edited
        .into_iter()
        .map(|(table, rows)| {
            let old = visible(&state.durable.tables[&table], tx.snapshot);
            let positions = match_positions(old.iter().map(|(_, version)| &version.row), &rows);
            // 仅保留未匹配或值已变化的行。重复行按出现顺序逐个抵消。
            let mut unchanged = HashSet::new();
            let mut appended = Vec::new();
            for (row, prior) in rows.into_iter().zip(positions) {
                if let Some(position) = prior
                    && old[position].1.row == row
                {
                    unchanged.insert(old[position].0);
                } else {
                    appended.push(row);
                }
            }
            let removed = old
                .into_iter()
                .map(|(id, _)| id)
                .filter(|id| !unchanged.contains(id))
                .collect();
            Ok(Change {
                table,
                removed,
                appended,
            })
        })
        .collect()
}

/// 用内部行号合并当前版本，无法按整数键删除时重建整表
fn merged_ops(state: &State, token: &str) -> io::Result<Vec<StorageOp>> {
    let mut result = Vec::new();
    for change in &state.transactions[token].plan {
        let history =
            state.durable.tables.get(&change.table).ok_or_else(|| {
                io::Error::other("serialization_failure: transaction table removed")
            })?;
        let table = &history.schema.table;
        let keys: Option<Vec<_>> = change
            .removed
            .iter()
            .map(|&id| {
                let row = &history.version(id, state.durable.csn)?.row;
                let key = row.get("id").and_then(scalar_int)?;
                (history.ids.get(&key) == Some(&Some(id))).then_some(key)
            })
            .collect();
        if let Some(ids) = keys {
            if !ids.is_empty() {
                result.push(StorageOp::Delete {
                    table: table.clone(),
                    ids,
                });
            }
            if !change.appended.is_empty() {
                result.push(StorageOp::Upsert {
                    table: table.clone(),
                    rows: change.appended.clone(),
                });
            }
        } else {
            let mut rows: Vec<_> = visible(history, state.durable.csn)
                .into_iter()
                .filter(|(id, _)| !change.removed.contains(id))
                .map(|(_, v)| v.row.clone())
                .collect();
            rows.extend(change.appended.iter().cloned());
            result.push(StorageOp::Replace {
                table: table.clone(),
                rows,
            });
        }
    }
    Ok(result)
}

/// 查找仍需保留的最早快照
fn oldest_snapshot(state: &State) -> Option<u64> {
    state
        .transactions
        .values()
        .filter(|tx| tx.aborted.is_none())
        .map(|tx| tx.snapshot)
        .min()
}

/// 查找从等待者回到自身的等待路径
fn cycle(state: &State, current: &str, target: &str, visited: &mut HashSet<String>) -> bool {
    if !visited.insert(current.to_owned()) {
        return false;
    }
    state.transactions.get(current).is_some_and(|tx| {
        tx.waiting
            .iter()
            .any(|owner| owner == target || cycle(state, owner, target, visited))
    })
}

/// 中止事务并释放其全部锁及等待边
fn abort(state: &mut State, token: &str, error: &str) {
    if let Some(tx) = state.transactions.get_mut(token) {
        tx.aborted = Some(error.to_owned());
        tx.held.clear();
        tx.waiting.clear();
    }
    for tx in state.transactions.values_mut() {
        tx.waiting.remove(token);
    }
}

/// 检查排他锁对应的结构和行版本
fn validate_key(state: &State, tx: &Transaction, key: &Key) -> io::Result<()> {
    let table = match key {
        Key::Table(id) | Key::Row(id, _) | Key::Unique(id, _, _) => id,
    };
    let expected = tx
        .schemas
        .iter()
        .find(|schema| schema.object_id == *table)
        .ok_or_else(|| io::Error::other("transaction schema missing"))?;
    let current = state
        .durable
        .tables
        .get(table)
        .ok_or_else(|| io::Error::other("serialization_failure: transaction object changed"))?;
    if !current.live
        || current.schema.database_id != expected.database_id
        || current.schema.table != expected.table
        || current.schema.schema_version != expected.schema_version
        || current.schema.columns != expected.columns
    {
        return Err(io::Error::other(
            "serialization_failure: transaction schema changed",
        ));
    }
    match key {
        Key::Row(_, id) => {
            let chain = current
                .rows
                .get(id)
                .ok_or_else(|| io::Error::other("serialization_failure: row was removed"))?;
            let before = chain
                .iter()
                .rev()
                .find(|v| v.begin <= tx.snapshot && v.end.is_none_or(|end| tx.snapshot < end));
            let latest = chain.last().filter(|v| v.end.is_none());
            if before.map(|v| v.value_begin) != latest.map(|v| v.value_begin) {
                return Err(io::Error::other(
                    "serialization_failure: row version changed",
                ));
            }
        }
        Key::Table(_) if current.changed > tx.snapshot => {
            return Err(io::Error::other("serialization_failure: table changed"));
        }
        _ => (),
    }
    Ok(())
}

/// 复查对象、行版本以及串行化读取依赖
fn validate(state: &State, token: &str, writes: bool) -> io::Result<()> {
    let tx = state
        .transactions
        .get(token)
        .ok_or_else(|| io::Error::other("transaction no longer exists"))?;
    if let Some(error) = &tx.aborted {
        return Err(io::Error::other(error.clone()));
    }
    for (key, _) in tx.held.iter().filter(|(_, exclusive)| **exclusive) {
        validate_key(state, tx, key)?;
    }
    if writes && tx.serializable {
        for id in &tx.reads {
            if state
                .durable
                .tables
                .get(id)
                .is_none_or(|table| !table.live || table.changed > tx.snapshot)
            {
                return Err(io::Error::other(
                    "serialization_failure: serializable read changed",
                ));
            }
        }
    }
    Ok(())
}

/// 按请求列复制一行快照
fn project(row: &Row, columns: Option<&[String]>) -> Row {
    match columns {
        None => row.clone(),
        Some(selected) => selected
            .iter()
            .filter_map(|column| row.get(column).map(|value| (column.clone(), value.clone())))
            .collect(),
    }
}

/// 只为可返回的快照行分配投影和排序空间
fn snapshot_rows(
    history: &History,
    snapshot: u64,
    range: Option<&KeyRange<'_>>,
    limit: usize,
    selected: Option<&[String]>,
    budget: &mut Option<usize>,
) -> io::Result<Vec<Row>> {
    if limit == 0 {
        return Ok(Vec::new());
    }
    let matching =
        versions(history, snapshot).filter(|(_, v)| range.is_none_or(|r| r.matches(&v.row)));
    let mut rows = Vec::new();
    if limit < history.rows.len() {
        // 版本链按内部编号存放，先保留逻辑顺序最早的引用。
        let mut prefix = BTreeMap::new();
        for (id, version) in matching {
            prefix.insert((version.order, id), &version.row);
            if prefix.len() > limit {
                prefix.pop_last();
            }
            if budget.is_some_and(|n| prefix.len() > n / 32) {
                return Err(io::Error::other("query_memory_limit: snapshot"));
            }
        }
        for row in prefix.into_values() {
            let row = project(row, selected);
            charge_row(budget, &row)?;
            rows.push(row);
        }
    } else {
        let mut ordered = Vec::new();
        for (id, version) in matching {
            let row = project(&version.row, selected);
            charge_row(budget, &row)?;
            ordered.push(((version.order, id), row));
        }
        ordered.sort_unstable_by_key(|(key, _)| *key);
        rows = ordered.into_iter().map(|(_, row)| row).collect();
    }
    Ok(rows)
}

/// 在事务结构上检查边界类型，拒绝无法编码的比较
fn snapshot_range<'a>(
    schema: &TableSchemaWire,
    range: &'a SnapshotRange,
) -> io::Result<KeyRange<'a>> {
    let column = schema
        .columns
        .iter()
        .find(|c| c.name == range.column)
        .ok_or_else(|| io::Error::other("unknown snapshot range column"))?;
    let ty = column.ty.trim().to_ascii_lowercase();
    let valid = |(value, _): &(serde_json::Value, bool)| match ty.as_str() {
        "int" | "integer" | "bigint" | "smallint" | "int2" | "int4" | "int8" => value.is_i64(),
        "str" | "text" | "string" | "varchar" => value.is_string(),
        _ => ty.starts_with("varchar(") && value.is_string(),
    };
    if (range.lo.is_none() && range.hi.is_none()) || !range.lo.iter().chain(&range.hi).all(valid) {
        return Err(io::Error::other("invalid snapshot range bounds"));
    }
    Ok(KeyRange::new(
        &range.column,
        range.lo.as_ref().map(|(v, closed)| (v, *closed)),
        range.hi.as_ref().map(|(v, closed)| (v, *closed)),
    ))
}

impl Mvcc {
    /// 打开版本目录，未提交事务不会跨进程存活
    pub(crate) fn open(directory: &Path) -> io::Result<Self> {
        let path = directory.join("mvcc.json");
        let mut durable = match std::fs::read(&path) {
            Ok(bytes) => serde_json::from_slice::<Durable>(&bytes).map_err(io::Error::other)?,
            Err(error) if error.kind() == io::ErrorKind::NotFound => Durable {
                format: 1,
                csn: 0,
                next_row: 0,
                tables: BTreeMap::new(),
            },
            Err(error) => return Err(error),
        };
        if !path.exists()
            && path
                .with_extension("delta")
                .metadata()
                .is_ok_and(|meta| meta.len() > 0)
        {
            return Err(io::Error::other("MVCC delta has no base snapshot"));
        }
        replay_deltas(&path.with_extension("delta"), &mut durable)?;
        if !matches!(durable.format, 1 | 2)
            || durable.tables.values().any(|table| {
                table.rows.iter().any(|(id, chain)| {
                    *id > durable.next_row
                        || chain.windows(2).any(|pair| pair[0].begin >= pair[1].begin)
                        || chain.iter().any(|v| {
                            v.begin > durable.csn
                                || v.end.is_some_and(|end| end <= v.begin || end > durable.csn)
                        })
                })
            })
        {
            return Err(io::Error::other("invalid MVCC version catalog"));
        }
        // 重启后没有旧事务，先回收残留历史，首次只读提交无需遍历行链。
        let pruned_through = durable.csn;
        prune_durable(&mut durable, pruned_through);
        for history in durable.tables.values_mut() {
            Arc::make_mut(history).rebuild_ids();
        }
        let nonce = format!(
            "{:x}-{}",
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .map_err(io::Error::other)?
                .as_nanos(),
            std::process::id()
        );
        Ok(Self {
            path,
            nonce,
            state: Mutex::new(State {
                durable,
                transactions: HashMap::new(),
                next_transaction: 0,
                pruned_through,
                pending_prune: Some(BTreeSet::new()),
            }),
            changed: Condvar::new(),
        })
    }

    /// 数据同步后原子发布版本目录并同步目录项
    fn persist_snapshot(&self, durable: &Durable) -> io::Result<()> {
        let temporary = self.path.with_extension("pending");
        let mut file = io::BufWriter::new(File::create(&temporary)?);
        serde_json::to_writer(&mut file, durable).map_err(io::Error::other)?;
        file.flush()?;
        file.get_ref().sync_all()?;
        drop(file);
        std::fs::rename(&temporary, &self.path)?;
        #[cfg(unix)]
        File::open(
            self.path
                .parent()
                .ok_or_else(|| io::Error::other("MVCC parent missing"))?,
        )?
        .sync_all()?;
        Ok(())
    }

    /// 检查版本增量是否需要归并
    fn needs_snapshot(&self, previous: &Durable) -> io::Result<bool> {
        let path = self.path.with_extension("delta");
        let log_size = std::fs::metadata(&path)
            .map(|meta| meta.len())
            .or_else(|error| {
                if error.kind() == io::ErrorKind::NotFound {
                    Ok(0)
                } else {
                    Err(error)
                }
            })?;
        let base_size = std::fs::metadata(&self.path)
            .map(|meta| meta.len())
            .or_else(|error| {
                if error.kind() == io::ErrorKind::NotFound {
                    Ok(0)
                } else {
                    Err(error)
                }
            })?;
        Ok(previous.format != 2 || base_size == 0 || log_size > base_size.max(1024 * 1024))
    }

    /// 快照同步后才允许截断已覆盖的增量
    fn consolidate(&self, durable: &Durable) -> io::Result<()> {
        self.persist_snapshot(durable)?;
        File::create(self.path.with_extension("delta"))?.sync_all()
    }

    /// 调用方持共享门和写锁，归并时释放状态锁
    pub(crate) fn prepare_snapshot(&self) -> io::Result<()> {
        let state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        if state.durable.format == 2 && self.needs_snapshot(&state.durable)? {
            let durable = state.durable.clone();
            drop(state);
            self.consolidate(&durable)?;
        }
        Ok(())
    }

    /// 追加变更行链并同步，达到快照大小后原子归并
    fn persist(&self, previous: &Durable, durable: &Durable, oldest: u64) -> io::Result<()> {
        if self.needs_snapshot(previous)? {
            return self.consolidate(durable);
        }
        let mut tables = BTreeMap::new();
        for (id, history) in &durable.tables {
            let prior = previous.tables.get(id);
            if prior.is_some_and(|old| Arc::ptr_eq(old, history)) {
                continue;
            }
            let rows = history
                .rows
                .iter()
                .filter(|(id, chain)| prior.and_then(|old| old.rows.get(id)) != Some(chain))
                .map(|(id, chain)| (*id, chain.clone()))
                .collect();
            let removed = prior
                .into_iter()
                .flat_map(|old| old.rows.keys())
                .filter(|id| !history.rows.contains_key(id))
                .copied()
                .collect();
            tables.insert(
                *id,
                TableDelta {
                    schema: history.schema.clone(),
                    changed: history.changed,
                    live: history.live,
                    rows,
                    removed,
                },
            );
        }
        let delta = Delta {
            format: 1,
            csn: durable.csn,
            next_row: durable.next_row,
            oldest,
            tables,
            removed: previous
                .tables
                .keys()
                .filter(|id| !durable.tables.contains_key(id))
                .copied()
                .collect(),
        };
        self.append_delta(&delta)
    }

    /// 同步完整增量帧后方可更新内存提交点
    fn append_delta(&self, delta: &Delta) -> io::Result<()> {
        let path = self.path.with_extension("delta");
        let body = serde_json::to_vec(delta).map_err(io::Error::other)?;
        let mut file = OpenOptions::new().create(true).append(true).open(path)?;
        write!(file, "{:016x} ", checksum(&body))?;
        file.write_all(&body)?;
        file.write_all(b"\n")?;
        file.sync_all()?;
        #[cfg(unix)]
        File::open(
            self.path
                .parent()
                .ok_or_else(|| io::Error::other("MVCC parent missing"))?,
        )?
        .sync_all()?;
        Ok(())
    }

    /// 已刷盘的同键更新或删除只发布受影响的版本链
    pub(crate) fn publish_keyed(
        &self,
        csn: u64,
        schema: &TableSchemaWire,
        deleted: &[Row],
        inserted: &[Row],
    ) -> io::Result<bool> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        let table = schema.object_id;
        let Some(history) = state.durable.tables.get(&table) else {
            return Ok(false);
        };
        if deleted.is_empty()
            || csn <= state.durable.csn
            || !history.live
            || history.schema.schema_version != schema.schema_version
            || history.schema.columns != schema.columns
            || history.schema.table != schema.table
            || history.schema.database_id != schema.database_id
            || self.needs_snapshot(&state.durable)?
        {
            return Ok(false);
        }
        let mut rows = BTreeMap::new();
        let mut keys = HashMap::new();
        for row in deleted {
            let Some(key) = row.get("id").and_then(serde_json::Value::as_i64) else {
                return Ok(false);
            };
            let Some(&Some(id)) = history.ids.get(&key) else {
                return Ok(false);
            };
            if keys.insert(key, id).is_some() {
                return Ok(false);
            }
            let mut chain = history.rows[&id].clone();
            let Some(old) = chain
                .last_mut()
                .filter(|v| v.end.is_none() && v.row == *row)
            else {
                return Ok(false);
            };
            old.end = Some(csn);
            rows.insert(id, chain);
        }
        // 堆表只向末尾追加，保留未修改行的序号和历史版本。
        let mut tail = history.tail;
        for row in inserted {
            let Some(id) = row
                .get("id")
                .and_then(serde_json::Value::as_i64)
                .and_then(|key| keys.remove(&key))
            else {
                return Ok(false);
            };
            let Some(order) = tail.checked_add(1) else {
                return Ok(false);
            };
            tail = order;
            let chain = rows
                .get_mut(&id)
                .ok_or_else(|| io::Error::other("MVCC row missing"))?;
            let old = chain
                .last()
                .ok_or_else(|| io::Error::other("MVCC chain empty"))?;
            let value_begin = if old.row == *row {
                old.value_begin
            } else {
                csn
            };
            chain.push(Version {
                begin: csn,
                end: None,
                value_begin,
                order,
                row: row.clone(),
            });
        }
        let update = TableDelta {
            schema: schema.clone(),
            changed: csn,
            live: true,
            rows,
            removed: Vec::new(),
        };
        let mut delta = Delta {
            format: 1,
            csn,
            next_row: state.durable.next_row,
            oldest: oldest_snapshot(&state).unwrap_or(csn),
            tables: BTreeMap::from([(table, update)]),
            removed: Vec::new(),
        };
        self.append_delta(&delta)?;
        let update = delta
            .tables
            .remove(&table)
            .ok_or_else(|| io::Error::other("MVCC delta missing"))?;
        if let Some(pending) = &mut state.pending_prune {
            pending.extend(update.rows.keys().map(|&id| (table, id)));
        }
        let history = Arc::make_mut(
            state
                .durable
                .tables
                .get_mut(&table)
                .ok_or_else(|| io::Error::other("MVCC table missing"))?,
        );
        for key in keys.keys() {
            history.ids.remove(key);
        }
        history.rows.extend(update.rows);
        history.tail = tail;
        history.changed = csn;
        history.schema = update.schema;
        state.durable.csn = csn;
        prune_state(&mut state, delta.oldest);
        self.changed.notify_all();
        Ok(true)
    }

    /// 为影子堆固定单表版本
    pub(crate) fn table_snapshot(&self, id: u64) -> io::Result<TableSnapshot> {
        let state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        let history = state
            .durable
            .tables
            .get(&id)
            .filter(|h| h.live)
            .ok_or_else(|| io::Error::other("migration snapshot missing"))?;
        Ok(TableSnapshot {
            history: Arc::clone(history),
            csn: state.durable.csn,
        })
    }

    /// 物理代次切换只推进提交点，复用逻辑版本
    pub(crate) fn publish_compaction(&self, csn: u64) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        if csn <= state.durable.csn {
            return Err(io::Error::other("invalid migration commit sequence"));
        }
        let mut next = state.durable.clone();
        next.csn = csn;
        self.persist(
            &state.durable,
            &next,
            oldest_snapshot(&state).unwrap_or(csn),
        )?;
        state.durable = next;
        self.changed.notify_all();
        Ok(())
    }

    /// 检查当前版本是否已覆盖提交点
    pub(crate) fn csn(&self) -> io::Result<u64> {
        Ok(self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?
            .durable
            .csn)
    }

    /// 将提交后的表行转换成稳定编号与版本链
    pub(crate) fn publish(
        &self,
        csn: u64,
        tables: Vec<(TableSchemaWire, Vec<Row>)>,
    ) -> io::Result<()> {
        let schemas = tables.iter().map(|(schema, _)| schema.clone()).collect();
        self.publish_changed(csn, schemas, tables)
    }

    /// 只重建受影响表，保留其余表的共享版本链
    pub(crate) fn publish_changed(
        &self,
        csn: u64,
        schemas: Vec<TableSchemaWire>,
        tables: Vec<(TableSchemaWire, Vec<Row>)>,
    ) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        if csn < state.durable.csn {
            return Err(io::Error::other("MVCC commit sequence moved backwards"));
        }
        let mut next = state.durable.clone();
        let current_ids: HashSet<_> = schemas.iter().map(|schema| schema.object_id).collect();
        for (schema, rows) in tables {
            let history = next.tables.entry(schema.object_id).or_insert_with(|| {
                Arc::new(History {
                    schema: schema.clone(),
                    changed: csn,
                    live: true,
                    rows: BTreeMap::new(),
                    ids: HashMap::new(),
                    tail: 0,
                })
            });
            let history = Arc::make_mut(history);
            let old: Vec<_> = visible(history, next.csn)
                .into_iter()
                .map(|(id, v)| (id, v.clone()))
                .collect();
            // 同一提交点重放只核对逻辑顺序，增量发布允许序号有间隙。
            if csn == next.csn && history.live && old.iter().map(|(_, v)| &v.row).eq(&rows) {
                history.schema = schema;
                continue;
            }
            let positions = match_positions(old.iter().map(|(_, version)| &version.row), &rows);
            let mut used = HashSet::new();
            let mut changed = history.schema.columns != schema.columns
                || history.schema.schema_version != schema.schema_version;
            for (position, (row, prior)) in rows.into_iter().zip(positions).enumerate() {
                let prior = prior.map(|position| &old[position]);
                let order = position as u64;
                if let Some((id, previous)) = prior {
                    used.insert(*id);
                    if previous.row == row && previous.order == order {
                        continue;
                    }
                    if previous.begin == csn {
                        return Err(io::Error::other(
                            "MVCC replay does not match published version",
                        ));
                    }
                    let chain = history
                        .rows
                        .get_mut(id)
                        .ok_or_else(|| io::Error::other("MVCC row missing"))?;
                    chain
                        .last_mut()
                        .ok_or_else(|| io::Error::other("MVCC chain empty"))?
                        .end = Some(csn);
                    let value_begin = if previous.row == row {
                        previous.value_begin
                    } else {
                        changed = true;
                        csn
                    };
                    chain.push(Version {
                        begin: csn,
                        end: None,
                        value_begin,
                        order,
                        row,
                    });
                } else {
                    next.next_row = next
                        .next_row
                        .checked_add(1)
                        .ok_or_else(|| io::Error::other("MVCC row id exhausted"))?;
                    history.rows.insert(
                        next.next_row,
                        vec![Version {
                            begin: csn,
                            end: None,
                            value_begin: csn,
                            order,
                            row,
                        }],
                    );
                    changed = true;
                }
            }
            for (id, previous) in &old {
                if !used.contains(id) {
                    if previous.begin == csn {
                        return Err(io::Error::other("MVCC replay removed a published row"));
                    }
                    history
                        .rows
                        .get_mut(id)
                        .and_then(|chain| chain.last_mut())
                        .ok_or_else(|| io::Error::other("MVCC row missing"))?
                        .end = Some(csn);
                    changed = true;
                }
            }
            history.rebuild_ids();
            history.schema = schema;
            history.live = true;
            if changed {
                history.changed = csn;
            }
        }
        for (id, history) in &mut next.tables {
            if !current_ids.contains(id) && history.live {
                let history = Arc::make_mut(history);
                history.live = false;
                for chain in history.rows.values_mut() {
                    if let Some(last) = chain.last_mut().filter(|v| v.end.is_none()) {
                        last.end = Some(csn);
                    }
                }
                history.changed = csn;
            }
        }
        next.csn = csn;
        next.format = 2;
        let oldest = oldest_snapshot(&state).unwrap_or(csn);
        // 新结束的版本在 csn 才能回收，旧快照仍可能保留它们。
        if state.pruned_through != oldest || oldest == csn {
            prune_durable(&mut next, oldest);
        } else {
            next.tables
                .retain(|_, history| history.live || !history.rows.is_empty());
        }
        self.persist(&state.durable, &next, oldest)?;
        state.durable = next;
        state.pruned_through = oldest;
        state.pending_prune = (oldest == csn).then(BTreeSet::new);
        self.changed.notify_all();
        Ok(())
    }

    /// 建立持有版本与结构引用的事务快照
    #[cfg(test)]
    pub(crate) fn begin(
        &self,
        schemas: Vec<TableSchemaWire>,
        serializable: bool,
    ) -> io::Result<(String, TableRows, u64)> {
        self.begin_selected(schemas, serializable, None)
    }

    /// 固定快照并只物化指定表，空列表只返回结构
    pub(crate) fn begin_selected(
        &self,
        schemas: Vec<TableSchemaWire>,
        serializable: bool,
        selected: Option<&[String]>,
    ) -> io::Result<(String, TableRows, u64)> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        state.next_transaction = state
            .next_transaction
            .checked_add(1)
            .ok_or_else(|| io::Error::other("transaction id exhausted"))?;
        let token = format!("{}-{}", self.nonce, state.next_transaction);
        let snapshot = state.durable.csn;
        let mut rows = Vec::new();
        for schema in &schemas {
            let history = state
                .durable
                .tables
                .get(&schema.object_id)
                .ok_or_else(|| io::Error::other("MVCC schema is not synchronized"))?;
            rows.push((
                schema.table.clone(),
                if selected.is_none_or(|names| names.contains(&schema.table)) {
                    visible(history, snapshot)
                        .into_iter()
                        .map(|(_, v)| v.row.clone())
                        .collect()
                } else {
                    Vec::new()
                },
            ));
        }
        state.transactions.insert(
            token.clone(),
            Transaction {
                snapshot,
                schemas,
                serializable,
                reads: BTreeSet::new(),
                held: BTreeMap::new(),
                waiting: HashSet::new(),
                aborted: None,
                plan: Vec::new(),
                preview: None,
            },
        );
        Ok((token, rows, snapshot))
    }

    /// 从事务原始快照按需读取表，不能读取后来的提交
    pub(crate) fn read(
        &self,
        mut budget: Option<usize>,
        token: &str,
        names: &[String],
        columns: &HashMap<String, Vec<String>>,
        slice: Option<&SnapshotSlice>,
        lookup: impl FnOnce(
            &str,
            Option<&KeyRange<'_>>,
            usize,
            Option<&[String]>,
        ) -> io::Result<Option<Vec<Row>>>,
    ) -> io::Result<(Vec<TableSchemaWire>, TableRows)> {
        if slice.is_some() && names.len() != 1 {
            return Err(io::Error::other("snapshot slice requires one table"));
        }
        let state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        validate(&state, token, false)?;
        let tx = &state.transactions[token];
        let mut schemas = Vec::new();
        let mut tables = Vec::new();
        for name in names {
            let schema = tx
                .schemas
                .iter()
                .find(|schema| schema.table == *name)
                .ok_or_else(|| io::Error::other("unknown transaction read table"))?;
            let history = state
                .durable
                .tables
                .get(&schema.object_id)
                .ok_or_else(|| io::Error::other("transaction history missing"))?;
            let selected = columns.get(name).map(Vec::as_slice);
            if let Some(slice) = slice {
                let range = slice
                    .range
                    .as_ref()
                    .map(|r| snapshot_range(schema, r))
                    .transpose()?;
                let limit = slice.limit.unwrap_or(usize::MAX);
                // 库读门保证当前堆与发布行序一致。旧快照只读版本链。
                let snapshot = tx.snapshot;
                let current = snapshot == state.durable.csn && history.live;
                let history = Arc::clone(history);
                let schema = schema.clone();
                drop(state);
                let rows =
                    if current && let Some(rows) = lookup(name, range.as_ref(), limit, selected)? {
                        for row in &rows {
                            charge_row(&mut budget, row)?;
                        }
                        rows
                    } else {
                        snapshot_rows(
                            &history,
                            snapshot,
                            range.as_ref(),
                            limit,
                            selected,
                            &mut budget,
                        )?
                    };
                return Ok((vec![schema], vec![(name.clone(), rows)]));
            }
            let rows = snapshot_rows(
                history,
                tx.snapshot,
                None,
                usize::MAX,
                selected,
                &mut budget,
            )?;
            tables.push((name.clone(), rows));
            schemas.push(schema.clone());
        }
        Ok((schemas, tables))
    }

    /// 获取增量行锁并检测跨请求等待环
    pub(crate) fn lock(&self, token: &str, ops: &[StorageOp], reads: &[String]) -> io::Result<()> {
        let result = self.lock_inner(token, ops, reads);
        if let Err(error) = &result {
            let message = error.to_string();
            if message.starts_with("serialization_failure:") {
                let mut state = self
                    .state
                    .lock()
                    .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
                abort(&mut state, token, &message);
                self.changed.notify_all();
            }
        }
        result
    }

    /// 锁等待期间持续复查已有写入版本
    fn lock_inner(&self, token: &str, ops: &[StorageOp], reads: &[String]) -> io::Result<()> {
        let deadline = Instant::now() + LOCK_TIMEOUT;
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        validate(&state, token, false)?;
        let tx = &state.transactions[token];
        let mut wanted = BTreeMap::new();
        let mut touched = BTreeSet::new();
        for name in reads {
            touched.insert(
                tx.schemas
                    .iter()
                    .find(|schema| schema.table == *name)
                    .ok_or_else(|| io::Error::other("unknown transaction read table"))?
                    .object_id,
            );
        }
        let changes = plans(&state, token, ops)?;
        for change in &changes {
            let table = change.table;
            let schema = tx
                .schemas
                .iter()
                .find(|schema| schema.object_id == table)
                .ok_or_else(|| io::Error::other("transaction schema missing"))?;
            wanted.insert(Key::Table(table), false);
            let history = &state.durable.tables[&table];
            let mut rows = Vec::new();
            for &id in &change.removed {
                wanted.insert(Key::Row(table, id), true);
                let old = history
                    .version(id, tx.snapshot)
                    .ok_or_else(|| io::Error::other("transaction row missing"))?;
                rows.push(&old.row);
            }
            rows.extend(&change.appended);
            for row in rows {
                let mut columns: BTreeSet<_> = schema
                    .columns
                    .iter()
                    .filter(|column| column.unique || column.primary_key)
                    .map(|column| column.name.as_str())
                    .collect();
                columns.insert("id");
                for column in columns {
                    if let Some(key) = unique_key(row, column) {
                        wanted.insert(Key::Unique(table, column.to_owned(), key), true);
                    }
                }
            }
        }
        state
            .transactions
            .get_mut(token)
            .ok_or_else(|| io::Error::other("transaction missing"))?
            .reads = touched;
        for (key, exclusive) in wanted {
            loop {
                let blockers: HashSet<_> = state
                    .transactions
                    .iter()
                    .filter(|(other, tx)| {
                        other.as_str() != token
                            && tx.aborted.is_none()
                            && tx.held.get(&key).is_some_and(|held| *held || exclusive)
                    })
                    .map(|(other, _)| other.clone())
                    .collect();
                if blockers.is_empty() {
                    // 持有状态锁时，只有新增排他锁需要校验。
                    if exclusive {
                        validate_key(&state, &state.transactions[token], &key)?;
                    }
                    let tx = state
                        .transactions
                        .get_mut(token)
                        .ok_or_else(|| io::Error::other("transaction missing"))?;
                    tx.waiting.clear();
                    tx.held
                        .entry(key.clone())
                        .and_modify(|held| *held |= exclusive)
                        .or_insert(exclusive);
                    break;
                }
                state
                    .transactions
                    .get_mut(token)
                    .ok_or_else(|| io::Error::other("transaction missing"))?
                    .waiting = blockers;
                if cycle(&state, token, token, &mut HashSet::new()) {
                    abort(&mut state, token, "deadlock_detected: transaction aborted");
                    self.changed.notify_all();
                    return Err(io::Error::other("deadlock_detected: transaction aborted"));
                }
                let remaining = deadline.saturating_duration_since(Instant::now());
                if remaining.is_zero() {
                    abort(&mut state, token, "lock_timeout: transaction aborted");
                    self.changed.notify_all();
                    return Err(io::Error::other("lock_timeout: transaction aborted"));
                }
                let (next, _) = self
                    .changed
                    .wait_timeout(state, remaining)
                    .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
                state = next;
                // 等待期间已释放状态锁，事务和版本都可能变化。
                validate(&state, token, false)?;
            }
        }
        validate(&state, token, false)?;
        let tx = state
            .transactions
            .get_mut(token)
            .ok_or_else(|| io::Error::other("transaction missing"))?;
        tx.plan = changes;
        tx.preview = None;
        Ok(())
    }

    /// 预览最终行集并缓存同一提交点的合并结果
    pub(crate) fn preview(
        &self,
        token: &str,
        schemas: Vec<TableSchemaWire>,
        changed_only: bool,
    ) -> io::Result<TableRows> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        let tx = state
            .transactions
            .get(token)
            .ok_or_else(|| io::Error::other("transaction no longer exists"))?;
        validate(&state, token, !tx.plan.is_empty())?;
        let ops = merged_ops(&state, token)?;
        // 单键修改不改变其他唯一键时，只需复核变更行的行级约束。
        let partial = if changed_only
            && let [schema] = schemas.as_slice()
            && let Some(change) = point_change(&state, tx, &ops)
            && change.table == schema.object_id
            && let Some(&id) = change.removed.first()
            && let Some(old) = state.durable.tables[&change.table].version(id, tx.snapshot)
        {
            change.appended.iter().all(|row| {
                schema
                    .columns
                    .iter()
                    .filter(|c| c.unique || c.primary_key)
                    .all(|c| row.get(&c.name) == old.row.get(&c.name))
            })
        } else {
            false
        };
        let mut tables: BTreeMap<_, _> = schemas
            .iter()
            .map(|schema| {
                let rows = state
                    .durable
                    .tables
                    .get(&schema.object_id)
                    .filter(|_| !partial)
                    .map(|history| {
                        visible(history, state.durable.csn)
                            .into_iter()
                            .map(|(_, v)| v.row.clone())
                            .collect()
                    })
                    .unwrap_or_default();
                (schema.table.clone(), rows)
            })
            .collect();
        for op in &ops {
            match op {
                StorageOp::Replace { table, rows } => {
                    tables.insert(table.clone(), rows.clone());
                }
                StorageOp::Upsert { table, rows } => tables
                    .get_mut(table)
                    .ok_or_else(|| io::Error::other("transaction table missing"))?
                    .extend(rows.iter().cloned()),
                StorageOp::Delete { table, ids } => {
                    let mut keys: HashSet<_> = ids.iter().copied().collect();
                    tables
                        .get_mut(table)
                        .ok_or_else(|| io::Error::other("transaction table missing"))?
                        .retain(|row| {
                            !row.get("id")
                                .and_then(scalar_int)
                                .is_some_and(|id| keys.remove(&id))
                        });
                }
            }
        }
        let csn = state.durable.csn;
        state
            .transactions
            .get_mut(token)
            .ok_or_else(|| io::Error::other("transaction missing"))?
            .preview = Some((csn, ops.into()));
        Ok(tables.into_iter().collect())
    }

    /// 提交前复查版本、锁覆盖和串行化读取
    pub(crate) fn commit_ops(&self, token: &str) -> io::Result<Arc<[StorageOp]>> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        let tx = state
            .transactions
            .get(token)
            .ok_or_else(|| io::Error::other("transaction no longer exists"))?;
        validate(&state, token, !tx.plan.is_empty())?;
        let ops = match &tx.preview {
            Some((csn, ops)) if *csn == state.durable.csn => Arc::clone(ops),
            Some(_) => {
                return Err(io::Error::other(
                    "serialization_failure: commit point changed",
                ));
            }
            None => merged_ops(&state, token)?.into(),
        };
        for op in ops.iter() {
            let table = match op {
                StorageOp::Upsert { table, .. }
                | StorageOp::Delete { table, .. }
                | StorageOp::Replace { table, .. } => table,
            };
            let schema = tx
                .schemas
                .iter()
                .find(|schema| schema.table == *table)
                .ok_or_else(|| io::Error::other("unknown transaction table"))?;
            if !tx.held.contains_key(&Key::Table(schema.object_id)) {
                return Err(io::Error::other("transaction write has no locks"));
            }
        }
        if tx.preview.is_none() {
            let csn = state.durable.csn;
            state
                .transactions
                .get_mut(token)
                .ok_or_else(|| io::Error::other("transaction missing"))?
                .preview = Some((csn, Arc::clone(&ops)));
        }
        Ok(ops)
    }

    /// 返回仍然存活的最老快照提交点
    pub(crate) fn oldest_snapshot(&self) -> io::Result<Option<u64>> {
        let state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        Ok(oldest_snapshot(&state))
    }

    /// 持库读门复查只读快照的对象身份及结构
    pub(crate) fn finish_read(&self, token: &str, catalog: &Catalog) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        validate(&state, token, false)?;
        let tx = &state.transactions[token];
        if !tx.plan.is_empty() || !tx.held.is_empty() {
            return Err(io::Error::other(
                "read-only finish rejected transaction with writes",
            ));
        }
        for schema in &tx.schemas {
            if schema.database_id != catalog.database_id
                || catalog.describe(&schema.table).is_none_or(|current| {
                    current.object_id != schema.object_id
                        || current.schema_version != schema.schema_version
                        || current.columns != schema.columns
                })
            {
                return Err(io::Error::other(
                    "serialization_failure: transaction object identity changed",
                ));
            }
        }
        self.release(&mut state, token);
        Ok(())
    }

    /// 结束事务并释放全部版本引用和行锁
    pub(crate) fn finish(&self, token: &str) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        self.release(&mut state, token);
        Ok(())
    }

    /// 移除事务并按剩余快照回收版本、唤醒等待者
    fn release(&self, state: &mut State, token: &str) {
        state.transactions.remove(token);
        let oldest = oldest_snapshot(state).unwrap_or(state.durable.csn);
        prune_state(state, oldest);
        for tx in state.transactions.values_mut() {
            tx.waiting.remove(token);
        }
        self.changed.notify_all();
    }

    /// 存储进入恢复封闭时唤醒并中止所有等待者
    pub(crate) fn fail_all(&self) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| io::Error::other("MVCC lock poisoned"))?;
        let tokens: Vec<_> = state.transactions.keys().cloned().collect();
        for token in tokens {
            abort(&mut state, &token, "storage recovery required");
        }
        self.changed.notify_all();
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::sync::Arc;

    // 验证版本可见性、并发行锁及持久化边界。

    /// 构造有主键和唯一用户名的表结构
    fn schema() -> TableSchemaWire {
        serde_json::from_value(json!({"table":"items","object_id":1,"schema_version":"1",
            "columns":[{"name":"id","ty":"Int","primary_key":true},
                       {"name":"name","ty":"String","unique":true}]}))
        .unwrap()
    }

    /// 构造两条固定身份的测试行
    fn rows(first: &str, second: &str) -> Vec<Row> {
        [json!({"id":1,"name":first}), json!({"id":2,"name":second})]
            .into_iter()
            .map(|row| serde_json::from_value(row).unwrap())
            .collect()
    }

    /// 建立最终行集计划
    fn replace(rows: Vec<Row>) -> Vec<StorageOp> {
        vec![StorageOp::Replace {
            table: "items".into(),
            rows,
        }]
    }

    /// 拒绝扫描与历史快照访问当前索引
    fn no_lookup(
        _: &str,
        _: Option<&KeyRange<'_>>,
        _: usize,
        _: Option<&[String]>,
    ) -> io::Result<Option<Vec<Row>>> {
        panic!("unexpected current index lookup")
    }

    /// 当前快照走索引，历史快照保留改键前的行
    #[test]
    fn point_reads_follow_snapshot_and_project_after_matching() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (token, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
        let names = ["items".into()];
        let columns = HashMap::from([("items".into(), vec!["name".into()])]);
        let point = |id| SnapshotSlice {
            range: Some(SnapshotRange {
                column: "id".into(),
                lo: Some((json!(id), true)),
                hi: Some((json!(id), true)),
            }),
            limit: None,
        };
        let (_, hit) = mvcc.read(
            None,
            &token,
            &names,
            &columns,
            Some(&point(1)),
            |name, range, _, selected| {
                assert_eq!(name, "items");
                assert!(range.unwrap().matches(&rows("a", "b")[0]));
                Ok(Some(vec![project(&rows("a", "b")[0], selected)]))
            },
        )?;
        assert_eq!(hit[0].1, [HashMap::from([("name".into(), json!("a"))])]);
        let (_, miss) = mvcc.read(
            None,
            &token,
            &names,
            &columns,
            Some(&point(3)),
            |_, _, _, _| Ok(Some(vec![])),
        )?;
        assert!(miss[0].1.is_empty());
        let mut next = rows("new", "b");
        next[0].insert("id".into(), json!(3));
        mvcc.publish(2, vec![(schema(), next)])?;
        assert_eq!(
            mvcc.read(None, &token, &names, &columns, Some(&point(1)), no_lookup)?
                .1,
            hit
        );
        assert_eq!(
            mvcc.read(None, &token, &names, &columns, Some(&point(3)), no_lookup)?
                .1,
            miss
        );
        mvcc.finish(&token)?;
        assert!(
            mvcc.read(None, &token, &names, &columns, Some(&point(1)), no_lookup)
                .is_err()
        );
        Ok(())
    }

    /// 宽范围退回完整版本集，先筛选再投影和截断
    #[test]
    fn wide_slice_keeps_heap_order_and_validates_bounds() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let dir = directory.path();
        let mvcc = Mvcc::open(dir)?;
        let mut heap = crate::heap::HeapTable::open_indexed(
            dir.join("items.db"),
            dir.join("items.idx"),
            4096,
            16,
            4,
        )?;
        let data: Vec<Row> = (1..=600)
            .rev()
            .map(|id| {
                HashMap::from([
                    ("id".into(), json!(id)),
                    ("name".into(), json!(id.to_string())),
                ])
            })
            .collect();
        heap.replace_all(&data)?;
        mvcc.publish(1, vec![(schema(), data)])?;
        let (token, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
        let names = ["items".into()];
        let columns = HashMap::from([("items".into(), vec!["name".into()])]);
        let slice = |upper| SnapshotSlice {
            range: Some(SnapshotRange {
                column: "id".into(),
                lo: None,
                hi: Some((upper, false)),
            }),
            limit: Some(2),
        };
        let (_, result) = mvcc.read(
            None,
            &token,
            &names,
            &columns,
            Some(&slice(json!(599))),
            |_, range, limit, selected| {
                let found = heap.snapshot_rows(range, limit, selected, None)?;
                assert!(found.is_none());
                Ok(found)
            },
        )?;
        assert_eq!(
            result[0].1,
            ["598", "597"].map(|name| HashMap::from([("name".into(), json!(name))]))
        );
        assert!(
            mvcc.read(
                None,
                &token,
                &names,
                &columns,
                Some(&slice(json!("599"))),
                no_lookup
            )
            .is_err()
        );
        mvcc.finish(&token)
    }

    /// 多表共享预算，投影和历史前缀只计返回行
    #[test]
    fn snapshot_budget_is_shared_and_resets_after_failure() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        let mut second = schema();
        second.table = "other".into();
        second.object_id = 2;
        let tables = vec![(schema(), rows("a", "b")), (second.clone(), rows("c", "d"))];
        mvcc.publish(1, tables)?;
        let (token, _, _) = mvcc.begin_selected(vec![schema(), second], false, Some(&[]))?;
        let names = ["items".to_owned(), "other".to_owned()];
        let columns = HashMap::from([
            ("items".into(), vec!["id".into()]),
            ("other".into(), vec!["id".into()]),
        ]);
        let err = mvcc
            .read(Some(447), &token, &names, &columns, None, no_lookup)
            .unwrap_err();
        assert_eq!(err.to_string(), "query_memory_limit: snapshot");
        let (_, result) = mvcc.read(Some(448), &token, &names, &columns, None, no_lookup)?;
        assert_eq!(result[1].1.len(), 2);
        mvcc.publish(2, vec![(schema(), rows("new", "values"))])?;
        let prefix = SnapshotSlice {
            range: None,
            limit: Some(1),
        };
        let (_, result) = mvcc.read(
            Some(112),
            &token,
            &names[..1],
            &columns,
            Some(&prefix),
            no_lookup,
        )?;
        assert_eq!(result[0].1, [HashMap::from([("id".into(), json!(1))])]);
        mvcc.finish(&token)
    }

    /// 延迟加载仍读取原始快照且投影不改变行数
    #[test]
    fn lazy_reads_keep_snapshot_and_project_columns() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (token, initial, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
        assert!(initial[0].1.is_empty());
        mvcc.publish(2, vec![(schema(), rows("aa", "bb"))])?;
        let columns = HashMap::from([("items".to_owned(), vec!["name".to_owned()])]);
        let (_, projected) =
            mvcc.read(None, &token, &["items".into()], &columns, None, no_lookup)?;
        assert_eq!(
            projected[0].1,
            vec![
                HashMap::from([("name".into(), json!("a"))]),
                HashMap::from([("name".into(), json!("b"))])
            ]
        );
        let (_, complete) = mvcc.read(
            None,
            &token,
            &["items".into()],
            &HashMap::new(),
            None,
            no_lookup,
        )?;
        assert_eq!(complete[0].1, rows("a", "b"));
        let (_, empty) = mvcc.read(
            None,
            &token,
            &["items".into()],
            &HashMap::from([("items".into(), Vec::new())]),
            None,
            no_lookup,
        )?;
        assert_eq!(empty[0].1.len(), 2);
        assert!(empty[0].1.iter().all(HashMap::is_empty));
        assert!(
            mvcc.read(
                None,
                &token,
                &["missing".into()],
                &HashMap::new(),
                None,
                no_lookup
            )
            .is_err()
        );
        mvcc.finish(&token)?;
        assert!(
            mvcc.read(
                None,
                &token,
                &["items".into()],
                &HashMap::new(),
                None,
                no_lookup
            )
            .is_err()
        );
        Ok(())
    }

    /// 重启时已过期的版本不留到首次查询回收
    #[test]
    fn reopen_reclaims_versions_pinned_by_lost_transactions() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
        mvcc.publish(2, vec![(schema(), rows("new", "b"))])?;
        drop(mvcc);
        let reopened = Mvcc::open(directory.path())?;
        let state = reopened.state.lock().unwrap();
        assert_eq!(state.pruned_through, 2);
        assert!(
            state.durable.tables[&1]
                .rows
                .values()
                .all(|chain| chain.len() == 1)
        );
        assert_eq!(
            visible(&state.durable.tables[&1], 2)[0].1.row["name"],
            "new"
        );
        Ok(())
    }

    /// 部分表发布与增量重开保留未修改表及旧版本
    #[test]
    fn changed_table_deltas_preserve_other_tables_and_reopen() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        let mut other = schema();
        other.table = "other".into();
        other.object_id = 2;
        let schemas = vec![schema(), other.clone()];
        mvcc.publish(1, vec![(schema(), rows("a", "b")), (other, rows("x", "y"))])?;
        let (token, _, _) = mvcc.begin_selected(schemas.clone(), false, Some(&[]))?;
        mvcc.publish_changed(2, schemas.clone(), vec![(schema(), rows("aa", "b"))])?;
        let base: Durable =
            serde_json::from_slice(&std::fs::read(directory.path().join("mvcc.json"))?)
                .map_err(io::Error::other)?;
        assert_eq!(base.csn, 1);
        assert!(directory.path().join("mvcc.delta").metadata()?.len() > 0);
        let (_, old) = mvcc.read(
            None,
            &token,
            &["items".into()],
            &HashMap::new(),
            None,
            no_lookup,
        )?;
        assert_eq!(old[0].1, rows("a", "b"));
        mvcc.finish(&token)?;
        drop(mvcc);
        let reopened = Mvcc::open(directory.path())?;
        let (_, latest, csn) = reopened.begin(schemas, false)?;
        assert_eq!(csn, 2);
        assert_eq!(latest[0].1, rows("aa", "b"));
        assert_eq!(latest[1].1, rows("x", "y"));
        // 同一已提交组重放不再改变可见行。
        reopened.publish_changed(2, vec![schema()], vec![(schema(), rows("aa", "b"))])?;
        drop(reopened);
        assert_eq!(Mvcc::open(directory.path())?.csn()?, 2);
        Ok(())
    }

    /// 完整记录损坏拒绝打开，撕裂尾部可恢复并继续追加
    #[test]
    fn delta_corruption_and_torn_tail_are_distinguished() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
        drop(mvcc);
        let path = directory.path().join("mvcc.delta");
        let valid = std::fs::read(&path)?;
        OpenOptions::new()
            .append(true)
            .open(&path)?
            .write_all(b"partial frame")?;
        let reopened = Mvcc::open(directory.path())?;
        assert_eq!(reopened.csn()?, 2);
        assert_eq!(std::fs::read(&path)?, valid);
        reopened.publish(3, vec![(schema(), rows("aaa", "b"))])?;
        drop(reopened);
        assert_eq!(Mvcc::open(directory.path())?.csn()?, 3);
        let mut corrupt = std::fs::read(&path)?;
        corrupt[0] = if corrupt[0] == b'0' { b'1' } else { b'0' };
        std::fs::write(&path, corrupt)?;
        assert!(Mvcc::open(directory.path()).is_err());
        std::fs::write(&path, valid)?;
        std::fs::remove_file(directory.path().join("mvcc.json"))?;
        assert!(Mvcc::open(directory.path()).is_err());
        Ok(())
    }

    /// 旧快照升级与日志归并中断均可重复打开
    #[test]
    fn legacy_snapshot_and_compacted_delta_remain_readable() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
        let mut durable = mvcc.state.lock().unwrap().durable.clone();
        mvcc.persist_snapshot(&durable)?;
        // 快照已发布而旧增量尚未截断。
        drop(mvcc);
        assert_eq!(Mvcc::open(directory.path())?.csn()?, 2);
        durable.format = 1;
        std::fs::write(
            directory.path().join("mvcc.json"),
            serde_json::to_vec(&durable).unwrap(),
        )?;
        let migrated = Mvcc::open(directory.path())?;
        migrated.publish(3, vec![(schema(), rows("aaa", "b"))])?;
        drop(migrated);
        assert_eq!(Mvcc::open(directory.path())?.csn()?, 3);
        Ok(())
    }

    /// 发布后旧快照保留且不同行修改可合并
    #[test]
    fn snapshots_merge_disjoint_rows_and_survive_restart() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (first, snapshot, _) = mvcc.begin(vec![schema()], false)?;
        let (second, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.lock(&first, &replace(rows("aa", "b")), &[])?;
        mvcc.lock(&second, &replace(rows("a", "bb")), &[])?;
        mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
        mvcc.finish(&first)?;
        let merged = mvcc.preview(&second, vec![schema()], false)?;
        assert_eq!(snapshot[0].1, rows("a", "b"));
        assert!(merged[0].1.contains(&rows("aa", "bb")[0]));
        assert!(merged[0].1.contains(&rows("aa", "bb")[1]));
        assert_eq!(mvcc.commit_ops(&second)?.len(), 2);
        mvcc.publish(3, vec![(schema(), merged[0].1.clone())])?;
        mvcc.finish(&second)?;
        drop(mvcc);
        let reopened = Mvcc::open(directory.path())?;
        let (_, latest, csn) = reopened.begin(vec![schema()], false)?;
        assert_eq!(csn, 3);
        assert_eq!(latest, merged);
        Ok(())
    }

    /// 同键发布保留旧快照与稳定行号，重新暂存使预览失效
    #[test]
    fn keyed_publish_preserves_versions_and_invalidates_preview() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        let initial = rows("a", "b");
        mvcc.publish(1, vec![(schema(), initial.clone())])?;
        let (reader, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
        let (writer, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
        let delete = StorageOp::Delete {
            table: "items".into(),
            ids: vec![1],
        };
        mvcc.lock(&writer, std::slice::from_ref(&delete), &[])?;
        assert!(mvcc.preview(&writer, vec![schema()], true)?[0].1.is_empty());
        let replacement = rows("new", "b");
        let insert = StorageOp::Upsert {
            table: "items".into(),
            rows: replacement[..1].to_vec(),
        };
        mvcc.lock(&writer, &[delete, insert], &[])?;
        assert!(
            mvcc.state.lock().unwrap().transactions[&writer]
                .preview
                .is_none()
        );
        // name 是唯一键，修改后请求局部预览仍需完整行集。
        assert_eq!(mvcc.preview(&writer, vec![schema()], true)?[0].1.len(), 2);
        assert_eq!(mvcc.commit_ops(&writer)?.len(), 2);
        assert!(mvcc.publish_keyed(2, &schema(), &initial[..1], &replacement[..1])?);
        mvcc.finish(&writer)?;
        let (_, old) = mvcc.read(
            None,
            &reader,
            &["items".into()],
            &HashMap::new(),
            None,
            no_lookup,
        )?;
        assert_eq!(old[0].1, initial);
        {
            let state = mvcc.state.lock().unwrap();
            let h = &state.durable.tables[&1];
            assert_eq!(h.ids[&1], Some(1));
            assert_eq!(h.rows[&1].len(), 2);
            assert_eq!(h.rows[&2].len(), 1);
            assert_eq!(h.rows[&2][0].begin, 1);
        }
        mvcc.finish(&reader)?;
        assert_eq!(
            mvcc.state.lock().unwrap().durable.tables[&1].rows[&1].len(),
            1
        );
        let (stale, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
        mvcc.lock(
            &stale,
            &[StorageOp::Delete {
                table: "items".into(),
                ids: vec![1],
            }],
            &[],
        )?;
        mvcc.preview(&stale, vec![schema()], true)?;
        assert!(mvcc.publish_keyed(3, &schema(), &initial[1..], &[])?);
        assert!(
            mvcc.commit_ops(&stale)
                .unwrap_err()
                .to_string()
                .contains("commit point changed")
        );
        mvcc.finish(&stale)?;
        drop(mvcc);
        let reopened = Mvcc::open(directory.path())?;
        let (_, current, _) = reopened.begin(vec![schema()], false)?;
        assert_eq!(current[0].1, replacement[..1]);
        Ok(())
    }

    /// 无键重复行按原序匹配并保留未改行身份
    #[test]
    fn keyless_duplicates_match_in_order() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        let mut table = schema();
        table.columns.remove(0);
        table.columns[0].unique = false;
        let a = Row::from([("name".into(), json!("a"))]);
        let b = Row::from([("name".into(), json!("b"))]);
        let c = Row::from([("name".into(), json!("c"))]);
        mvcc.publish(
            1,
            vec![(table.clone(), vec![a.clone(), b.clone(), a.clone()])],
        )?;
        let (token, _, _) = mvcc.begin(vec![table.clone()], false)?;
        let edited = vec![b, a, c];
        mvcc.lock(&token, &replace(edited.clone()), &[])?;
        {
            let state = mvcc.state.lock().unwrap();
            let held = &state.transactions[&token].held;
            assert_eq!(held.get(&Key::Row(1, 3)), Some(&true));
            assert!(!held.contains_key(&Key::Row(1, 1)));
        }
        mvcc.publish(2, vec![(table, edited)])?;
        mvcc.finish(&token)?;
        let state = mvcc.state.lock().unwrap();
        let ids: Vec<_> = visible(&state.durable.tables[&1], 2)
            .into_iter()
            .map(|(id, _)| id)
            .collect();
        assert_eq!(ids, [2, 1, 4]);
        Ok(())
    }

    /// 批量加锁先报告旧版本冲突再等后续锁
    #[test]
    fn stale_row_fails_before_waiting_for_next_lock() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (stale, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
        let (owner, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.lock(&owner, &replace(rows("aa", "bb")), &[])?;
        let error = mvcc
            .lock(&stale, &replace(rows("x", "y")), &[])
            .unwrap_err();
        assert_eq!(
            error.to_string(),
            "serialization_failure: row version changed"
        );
        mvcc.finish(&stale)?;
        mvcc.finish(&owner)
    }

    /// 写锁等待释放后拒绝旧版本更新
    #[test]
    fn waiter_rechecks_version_after_owner_commits() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Arc::new(Mvcc::open(directory.path())?);
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (first, _, _) = mvcc.begin(vec![schema()], false)?;
        let (second, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.lock(&first, &replace(rows("aa", "b")), &[])?;
        let worker = Arc::clone(&mvcc);
        let waiting = second.clone();
        let thread =
            std::thread::spawn(move || worker.lock(&waiting, &replace(rows("ab", "b")), &[]));
        let deadline = Instant::now() + Duration::from_secs(2);
        loop {
            if !mvcc.state.lock().unwrap().transactions[&second]
                .waiting
                .is_empty()
            {
                break;
            }
            assert!(Instant::now() < deadline, "waiter did not enter lock wait");
            std::thread::yield_now();
        }
        mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
        mvcc.finish(&first)?;
        assert!(
            thread
                .join()
                .unwrap()
                .unwrap_err()
                .to_string()
                .contains("serialization_failure")
        );
        mvcc.finish(&second)?;
        Ok(())
    }

    /// 等待环中止一个事务并唤醒另一个
    #[test]
    fn deadlock_aborts_victim_and_releases_locks() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Arc::new(Mvcc::open(directory.path())?);
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (first, _, _) = mvcc.begin(vec![schema()], false)?;
        let (second, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.lock(&first, &replace(rows("aa", "b")), &[])?;
        mvcc.lock(&second, &replace(rows("a", "bb")), &[])?;
        let worker = Arc::clone(&mvcc);
        let waiting = first.clone();
        let thread =
            std::thread::spawn(move || worker.lock(&waiting, &replace(rows("aa", "bb")), &[]));
        let deadline = Instant::now() + Duration::from_secs(2);
        loop {
            if !mvcc.state.lock().unwrap().transactions[&first]
                .waiting
                .is_empty()
            {
                break;
            }
            assert!(Instant::now() < deadline, "waiter did not enter lock wait");
            std::thread::yield_now();
        }
        assert!(
            mvcc.lock(&second, &replace(rows("aa", "bb")), &[])
                .unwrap_err()
                .to_string()
                .contains("deadlock_detected")
        );
        thread.join().unwrap()?;
        assert!(mvcc.preview(&second, vec![schema()], false).is_err());
        mvcc.finish(&first)?;
        mvcc.finish(&second)?;
        Ok(())
    }

    /// 取消等待者会唤醒请求并释放其旧锁
    #[test]
    fn rollback_cancels_waiting_request() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Arc::new(Mvcc::open(directory.path())?);
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (owner, _, _) = mvcc.begin(vec![schema()], false)?;
        let (waiter, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.lock(&owner, &replace(rows("aa", "b")), &[])?;
        let worker = Arc::clone(&mvcc);
        let waiting = waiter.clone();
        let thread =
            std::thread::spawn(move || worker.lock(&waiting, &replace(rows("ab", "b")), &[]));
        let deadline = Instant::now() + Duration::from_secs(2);
        loop {
            if !mvcc.state.lock().unwrap().transactions[&waiter]
                .waiting
                .is_empty()
            {
                break;
            }
            assert!(Instant::now() < deadline);
            std::thread::yield_now();
        }
        mvcc.finish(&waiter)?;
        assert!(
            thread
                .join()
                .unwrap()
                .unwrap_err()
                .to_string()
                .contains("no longer exists")
        );
        mvcc.finish(&owner)?;
        assert_eq!(mvcc.oldest_snapshot()?, None);
        Ok(())
    }

    /// 超时中止并释放已有行锁
    #[test]
    fn lock_timeout_aborts_transaction() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (owner, _, _) = mvcc.begin(vec![schema()], false)?;
        let (waiter, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.lock(&owner, &replace(rows("aa", "b")), &[])?;
        let error = mvcc
            .lock(&waiter, &replace(rows("ab", "b")), &[])
            .unwrap_err();
        assert!(error.to_string().starts_with("lock_timeout:"));
        assert!(
            mvcc.state.lock().unwrap().transactions[&waiter]
                .held
                .is_empty()
        );
        mvcc.finish(&owner)?;
        mvcc.finish(&waiter)?;
        Ok(())
    }

    /// 活跃旧快照阻止回收，结束后释放过期版本
    #[test]
    fn old_snapshot_pins_versions_until_finish() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (token, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
        let (newer, _, _) = mvcc.begin(vec![schema()], false)?;
        mvcc.finish(&newer)?;
        {
            let state = mvcc.state.lock().unwrap();
            assert_eq!(
                visible(&state.durable.tables[&1], 1)[0].1.row,
                rows("a", "b")[0]
            );
            assert!(
                state.durable.tables[&1]
                    .rows
                    .values()
                    .any(|chain| chain.len() == 2)
            );
        }
        mvcc.finish(&token)?;
        let state = mvcc.state.lock().unwrap();
        assert!(
            state.durable.tables[&1]
                .rows
                .values()
                .all(|chain| chain.len() == 1)
        );
        Ok(())
    }

    /// 串行化事务拒绝读依赖中的幻行
    #[test]
    fn serializable_rejects_changed_read_dependency() -> io::Result<()> {
        let directory = tempfile::tempdir()?;
        let mvcc = Mvcc::open(directory.path())?;
        mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
        let (token, _, _) = mvcc.begin(vec![schema()], true)?;
        mvcc.lock(&token, &replace(rows("aa", "b")), &["items".into()])?;
        let mut inserted = rows("a", "b");
        inserted.push(serde_json::from_value(json!({"id":3,"name":"c"})).unwrap());
        mvcc.publish(2, vec![(schema(), inserted)])?;
        assert!(
            mvcc.preview(&token, vec![schema()], false)
                .unwrap_err()
                .to_string()
                .contains("serializable read changed")
        );
        Ok(())
    }
}
