use super::Server;
use crate::heap::{HeapTable, row_key, scalar_int};
use crate::wal::{WalOp, committed_ops, records_after};
use crate::{log_debug, log_info, log_warn};
use std::collections::{HashMap, HashSet};
use std::io::Error;
use std::sync::atomic::Ordering;

// 恢复已提交的 WAL，核验重放结果并重建派生索引。

impl Server {
    /// 重放残留 WAL：检查点之后的已提交组重放，未提交组丢弃
    pub(super) fn recover_wal(&self) -> std::io::Result<()> {
        std::fs::create_dir_all(&self.cfg.data_dir)?;
        let wal = &self.wal;
        let checkpoint = wal.read_checkpoint()?.unwrap_or(0);
        let scan = wal.read_all()?;
        let pending = records_after(&scan.records, checkpoint);
        let records = committed_ops(&pending);
        let max_lsn = pending
            .iter()
            .rev()
            .find(|(_, op)| matches!(op, WalOp::Commit))
            .map(|(lsn, _)| *lsn)
            .or_else(|| records.last().map(|(lsn, _)| *lsn))
            .unwrap_or(checkpoint);
        let published = self.mvcc.csn()?;
        if published > max_lsn {
            return Err(Error::other("MVCC version is ahead of recoverable WAL"));
        }
        if records.is_empty() {
            // 只剩已检查点的前缀或未提交的尾部。
            if wal.path().exists() {
                wal.clear()?;
            }
            return Ok(());
        }
        log_warn!(core, "replaying {} committed WAL records", records.len());
        let mut unkeyed = HashMap::new();
        for (_, op) in &records {
            if let (Some(table), Some(rows)) = (op.table(), op.inserted_rows())
                && rows.iter().any(|row| row_key(row, "id").is_none())
            {
                unkeyed.entry(table).or_insert_with(Vec::new);
            }
        }
        if !unkeyed.is_empty() && published != checkpoint && published != max_lsn {
            return Err(Error::other("missing MVCC boundary for WAL append"));
        }
        for (_, op) in &records {
            if let Some(ops) = op.table().and_then(|table| unkeyed.get_mut(table)) {
                ops.push(op);
            }
        }
        self.page_lsn.store(max_lsn, Ordering::Release);
        self.rebuild_recovery_indexes(&records)?;
        for (_, op) in &records {
            if let Some(table) = op.table()
                && let Some(ops) = unkeyed.get_mut(table)
            {
                if !ops.is_empty() {
                    self.replay_unkeyed(table, ops, published == max_lsn)?;
                    ops.clear();
                }
                continue;
            }
            self.replay_op(op)?;
            self.flush_op_tables(op)?;
        }
        self.flush_all_tables()?;
        self.publish_mvcc(max_lsn)?;
        wal.write_checkpoint(max_lsn)?;
        wal.clear()?;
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

    /// 按已发布的行序核对无键追加，只补未落盘的后缀
    fn replay_unkeyed(
        &self,
        table: &str,
        changes: &[&WalOp],
        published: bool,
    ) -> std::io::Result<()> {
        let ops = changes.iter().copied();
        let mut append_only = true;
        for op in ops.clone() {
            match op {
                WalOp::Insert { .. } | WalOp::InsertBatch { .. } => {}
                WalOp::ReplaceAll { .. } | WalOp::DeleteKeys { .. } => append_only = false,
                _ => return Err(Error::other("unsupported schema change with WAL append")),
            }
        }
        let id = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?
            .describe(table)
            .map(|schema| schema.object_id);
        let snapshot = self.mvcc.recovery_snapshot(table, id)?;
        let prior = snapshot.iter().flat_map(|s| s.rows());
        let mut stored = self.with_table(table, |heap| heap.scan())?;
        if published {
            // 版本发布晚于所有堆页，不能再将同一提交追加一次。
            let mut suffix = stored.iter().rev();
            if snapshot.is_none()
                || !prior.eq(&stored)
                || (append_only
                    && ops
                        .filter_map(WalOp::inserted_rows)
                        .flatten()
                        .rev()
                        .any(|row| suffix.next() != Some(row)))
            {
                return Err(Error::other("WAL append differs from published MVCC rows"));
            }
        } else if append_only {
            let mut tail = stored.iter();
            for row in prior {
                if tail.next() != Some(row) {
                    return Err(Error::other("WAL append differs from checkpoint rows"));
                }
            }
            let mut batch = ops.filter_map(WalOp::inserted_rows).flatten();
            for row in tail {
                if batch.next() != Some(row) {
                    return Err(Error::other("WAL append conflicts with stored prefix"));
                }
            }
            let start = stored.len();
            stored.extend(batch.cloned());
            self.with_table(table, |heap| heap.insert_rows(&stored[start..]))?;
        } else {
            // 同一事务还删除或替换了旧行，按检查点和完整写集还原。
            let mut expected = prior.cloned().collect();
            Self::apply_row_changes(&mut expected, ops);
            if stored != expected {
                self.with_table(table, |heap| heap.replace_all(&expected))?;
                stored = expected;
            }
        }
        let mut catalog = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?;
        catalog.rebuild_stats(table, &stored)?;
        catalog.save(self.catalog_path())
    }

    /// 重放一条操作：数据已经生效的不再重复写
    fn replay_op(&self, op: &WalOp) -> std::io::Result<()> {
        if let (Some(table), Some(rows)) = (op.table(), op.inserted_rows())
            && self.table_exists(table)?
        {
            let stored = self.with_table(table, |heap| heap.scan())?;
            let known: std::collections::HashMap<_, _> = stored
                .iter()
                .filter_map(|row| row_key(row, "id").map(|key| (key, row)))
                .collect();
            let mut missing = Vec::new();
            for row in rows {
                match row_key(row, "id").and_then(|key| known.get(&key)) {
                    Some(existing) if *existing != row => {
                        return Err(std::io::Error::other("WAL row conflicts with stored id"));
                    }
                    Some(_) => {}
                    None => missing.push(row.clone()),
                }
            }
            if missing.is_empty() {
                return Ok(());
            }
            return self.apply_op(
                &WalOp::InsertBatch {
                    table: table.to_owned(),
                    rows: missing,
                },
                &mut Vec::new(),
            );
        }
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
        if self.op_already_applied(op)? {
            log_debug!(core, "WAL record already applied, skipping");
            return Ok(());
        }
        self.apply_op(op, &mut Vec::new())
    }

    /// 这条操作对应的数据是不是已经落盘了
    fn op_already_applied(&self, op: &WalOp) -> std::io::Result<bool> {
        match op {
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
}
