use super::Server;
use crate::catalog::normalize_type;
use crate::heap::scalar_int;
use crate::protocol::{Row, SchemaColumn, reserved_table, valid_storage_name};
use crate::wal::WalOp;
use serde_json::Value;
use std::collections::{HashMap, HashSet};
use std::io::{Error, Result};

// 在提交前按最终行集复核单列外键，直接删除的级联写入同一 WAL 组。

struct Reference {
    child: String,
    field: String,
    parent: String,
    key: String,
    cascade: bool,
    integer: bool,
}

impl Reference {
    /// 限定索引查找和外键判等的值类型
    fn valid(&self, value: &Value) -> bool {
        if self.integer {
            value.is_i64()
        } else {
            value.is_string()
        }
    }

    /// 复用语句和事务的外键错误
    fn violation(&self) -> Error {
        Error::other(format!(
            "foreign key violation: {}.{} references {}.{}",
            self.child, self.field, self.parent, self.key
        ))
    }
}

/// 校验父列类型和唯一性，拒绝跨库及系统表引用
fn reference(
    child: &str,
    column: &SchemaColumn,
    parent: &str,
    key: &str,
    cascade: bool,
    target: &[SchemaColumn],
) -> Result<Reference> {
    let ty = normalize_type(&column.ty);
    let integer = matches!(ty.as_str(), "int" | "smallint" | "bigint");
    let text = ty == "str" || ty.starts_with("varchar(") || ty.starts_with("char(");
    if child == parent
        || reserved_table(child)
        || reserved_table(parent)
        || !valid_storage_name(parent)
        || !valid_storage_name(key)
        || !(integer || text)
        || cascade && (!integer || key != "id")
        || !target
            .iter()
            .any(|c| c.name == key && (c.primary_key || c.unique) && normalize_type(&c.ty) == ty)
    {
        return Err(Error::other(
            "foreign key: invalid parent key or incompatible type",
        ));
    }
    Ok(Reference {
        child: child.into(),
        field: column.name.clone(),
        parent: parent.into(),
        key: key.into(),
        cascade,
        integer,
    })
}

impl Server {
    /// 仅复制受影响的关系，访问堆之前释放目录锁
    fn references(&self, ops: &[WalOp]) -> Result<Vec<Reference>> {
        let catalog = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?;
        let mut result = Vec::new();
        let replacement = |name: &str| ops.iter().find(|op| op.table() == Some(name));
        for (child, schema) in catalog.all_tables() {
            if matches!(replacement(child), Some(WalOp::DropTable { .. })) {
                continue;
            }
            let columns = match replacement(child) {
                Some(WalOp::ReplaceSchema { columns, .. }) => columns,
                _ => &schema.columns,
            };
            for column in columns {
                let Some((parent, key, cascade)) = &column.references else {
                    continue;
                };
                let change = replacement(parent);
                if change.is_none() && replacement(child).is_none() {
                    continue;
                }
                let target = match change {
                    Some(WalOp::DropTable { .. }) => {
                        return Err(Error::other("foreign key: parent is still referenced"));
                    }
                    Some(WalOp::HideColumn { column, .. } | WalOp::DropColumn { column, .. })
                        if column == key =>
                    {
                        return Err(Error::other("foreign key: parent key is still referenced"));
                    }
                    Some(WalOp::ReplaceSchema { columns, .. }) => columns,
                    _ => {
                        &catalog
                            .describe(parent)
                            .ok_or_else(|| Error::other("foreign key: missing parent"))?
                            .columns
                    }
                };
                result.push(reference(child, column, parent, key, *cascade, target)?);
            }
        }
        for op in ops {
            if let WalOp::CreateTable { table, columns, .. } = op {
                for col in columns {
                    if let Some((parent, key, cascade)) = &col.references {
                        let target = catalog
                            .describe(parent)
                            .ok_or_else(|| Error::other("foreign key: missing parent"))?;
                        reference(table, col, parent, key, *cascade, &target.columns)?;
                    }
                }
            }
        }
        Ok(result)
    }

    /// 按 WAL 顺序模拟该表最终状态
    fn reference_rows(&self, name: &str, ops: &[WalOp]) -> Result<Vec<Row>> {
        let mut rows = self.with_existing_table(name, |heap| heap.scan())?;
        Self::apply_row_changes(&mut rows, ops.iter().filter(|op| op.table() == Some(name)));
        Ok(rows)
    }

    /// 将单表的写入依次应用到已有行集
    pub(super) fn apply_row_changes<'a>(rows: &mut Vec<Row>, ops: impl Iterator<Item = &'a WalOp>) {
        for op in ops {
            match op {
                WalOp::Insert { row, .. } => rows.push(row.clone()),
                WalOp::InsertBatch { rows: batch, .. } => rows.extend_from_slice(batch),
                WalOp::ReplaceAll { rows: next, .. }
                | WalOp::ReplaceSchema { rows: next, .. }
                | WalOp::DropColumn { rows: next, .. } => rows.clone_from(next),
                WalOp::DeleteKeys { keys, .. } => {
                    let remove: HashSet<_> = keys.iter().copied().collect();
                    rows.retain(|row| {
                        row.get("id")
                            .and_then(scalar_int)
                            .is_none_or(|id| !remove.contains(&id))
                    });
                }
                _ => {}
            }
        }
    }

    /// 先取命中行，再按日志顺序合并本组修改
    fn matching_rows(
        &self,
        table: &str,
        column: &str,
        keys: &HashSet<Value>,
        ops: &[WalOp],
    ) -> Result<Vec<Row>> {
        if keys.is_empty() {
            return Ok(Vec::new());
        }
        let mut rows = self.with_existing_table(table, |heap| {
            let mut found = Vec::new();
            for key in keys {
                let bound = Some((key, true));
                let Some(batch) = heap.scan_range(column, bound, bound)? else {
                    return heap.scan();
                };
                found.extend(batch);
            }
            Ok(found)
        })?;
        Self::apply_row_changes(&mut rows, ops.iter().filter(|op| op.table() == Some(table)));
        rows.retain(|row| row.get(column).is_some_and(|v| keys.contains(v)));
        Ok(rows)
    }

    /// 收集新增引用和可能消失或重复的父键
    fn affected_keys(&self, edge: &Reference, ops: &[WalOp]) -> Result<Option<HashSet<Value>>> {
        let mut keys = HashSet::new();
        for op in ops {
            let parent = op.table() == Some(&edge.parent);
            if !parent && op.table() != Some(&edge.child) {
                continue;
            }
            let rows = match op {
                WalOp::Insert { row, .. } => std::slice::from_ref(row),
                WalOp::InsertBatch { rows, .. } => rows.as_slice(),
                WalOp::DeleteKeys { table, keys: ids } => {
                    if parent {
                        self.with_existing_table(table, |heap| {
                            for &id in ids {
                                for row in heap.get_all_by_column_key("id", id)? {
                                    if let Some(v) = row.get(&edge.key).filter(|v| !v.is_null()) {
                                        keys.insert(v.clone());
                                    }
                                }
                            }
                            Ok(())
                        })?;
                    }
                    continue;
                }
                _ => return Ok(None),
            };
            let column = if parent { &edge.key } else { &edge.field };
            for value in rows
                .iter()
                .filter_map(|r| r.get(column))
                .filter(|v| !v.is_null())
            {
                keys.insert(value.clone());
            }
        }
        Ok(keys.iter().all(|v| edge.valid(v)).then_some(keys))
    }

    /// 只对最终缺失的父键查找剩余引用
    fn check_keys(&self, edge: &Reference, mut keys: HashSet<Value>, ops: &[WalOp]) -> Result<()> {
        let parents = self.matching_rows(&edge.parent, &edge.key, &keys, ops)?;
        for row in parents {
            if !keys.remove(&row[&edge.key]) {
                return Err(Error::other("foreign key: invalid or duplicate parent key"));
            }
        }
        if !self
            .matching_rows(&edge.child, &edge.field, &keys, ops)?
            .is_empty()
        {
            return Err(edge.violation());
        }
        Ok(())
    }

    /// 整表替换或结构变更时复核完整行集
    pub(super) fn validate_references(&self, ops: &[WalOp]) -> Result<()> {
        let mut tables = HashMap::new();
        for edge in self.references(ops)? {
            if let Some(keys) = self.affected_keys(&edge, ops)? {
                self.check_keys(&edge, keys, ops)?;
                continue;
            }
            for table in [&edge.child, &edge.parent] {
                if !tables.contains_key(table) {
                    tables.insert(table.clone(), self.reference_rows(table, ops)?);
                }
            }
            let mut keys = HashSet::new();
            for value in tables[&edge.parent]
                .iter()
                .filter_map(|r| r.get(&edge.key))
                .filter(|v| !v.is_null())
            {
                if !edge.valid(value) || !keys.insert(value) {
                    return Err(Error::other("foreign key: invalid or duplicate parent key"));
                }
            }
            for value in tables[&edge.child]
                .iter()
                .filter_map(|r| r.get(&edge.field))
                .filter(|v| !v.is_null())
            {
                if !keys.contains(value) {
                    return Err(edge.violation());
                }
            }
        }
        Ok(())
    }

    /// 直接删除沿身份键展开，事务提交使用已暂存的写集
    pub(super) fn cascade_deletes(&self, table: &str, keys: &[i64]) -> Result<Vec<WalOp>> {
        let mut pending = vec![(
            table.to_owned(),
            keys.iter().copied().collect::<HashSet<_>>(),
        )];
        let mut changes = Vec::new();
        while let Some((name, ids)) = pending.pop() {
            let request = WalOp::DeleteKeys {
                table: name.clone(),
                keys: Vec::new(),
            };
            let edges = self.references(&[request])?;
            let keys = ids.iter().copied().map(Value::from).collect();
            for edge in edges.into_iter().filter(|e| e.parent == name && e.cascade) {
                let matched = self.matching_rows(&edge.child, &edge.field, &keys, &changes)?;
                if matched.is_empty() {
                    continue;
                }
                // 无法用唯一整数身份键覆盖全部命中行时保留整表替换。
                let selected = matched
                    .iter()
                    .map(|r| r.get("id").and_then(Value::as_i64))
                    .collect::<Option<HashSet<_>>>();
                if let Some(removed) = selected
                    && removed.len() == matched.len()
                    && self.with_existing_table(&edge.child, |heap| {
                        for &id in &removed {
                            if heap.id_key_count(&crate::heap::key_of(id))? != 1 {
                                return Ok(false);
                            }
                        }
                        Ok(true)
                    })?
                {
                    changes.push(WalOp::DeleteKeys {
                        table: edge.child.clone(),
                        keys: removed.iter().copied().collect(),
                    });
                    pending.push((edge.child, removed));
                    continue;
                }
                let mut rows = self.reference_rows(&edge.child, &changes)?;
                let count = rows.len();
                let mut removed = HashSet::new();
                rows.retain(|row| {
                    let delete = row
                        .get(&edge.field)
                        .and_then(scalar_int)
                        .is_some_and(|key| ids.contains(&key));
                    if delete && let Some(id) = row.get("id").and_then(scalar_int) {
                        removed.insert(id);
                    }
                    !delete
                });
                if count != rows.len() {
                    if !removed.is_empty() {
                        pending.push((edge.child.clone(), removed));
                    }
                    changes.push(WalOp::ReplaceAll {
                        table: edge.child,
                        rows,
                    });
                }
            }
        }
        Ok(changes)
    }
}
