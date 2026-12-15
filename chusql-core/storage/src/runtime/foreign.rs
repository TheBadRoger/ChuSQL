use super::Server;
use crate::catalog::normalize_type;
use crate::heap::scalar_int;
use crate::protocol::{Row, SchemaColumn, reserved_table, valid_storage_name};
use crate::wal::WalOp;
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

    /// 用提交时的父键集合检查子行，拒绝悬空引用
    pub(super) fn validate_references(&self, ops: &[WalOp]) -> Result<()> {
        let mut tables = HashMap::new();
        for edge in self.references(ops)? {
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
                if !(if edge.integer {
                    value.is_i64()
                } else {
                    value.is_string()
                }) || !keys.insert(value)
                {
                    return Err(Error::other("foreign key: invalid or duplicate parent key"));
                }
            }
            for value in tables[&edge.child]
                .iter()
                .filter_map(|r| r.get(&edge.field))
                .filter(|v| !v.is_null())
            {
                if !keys.contains(value) {
                    return Err(Error::other(format!(
                        "foreign key violation: {}.{} references {}.{}",
                        edge.child, edge.field, edge.parent, edge.key
                    )));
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
            for edge in edges.into_iter().filter(|e| e.parent == name && e.cascade) {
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
