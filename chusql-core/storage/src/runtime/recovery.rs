use super::Server;
use crate::heap::{HeapTable, row_key, scalar_int};
use crate::protocol::Row;
use crate::wal::{WalOp, committed_ops, records_after};
use crate::{log_debug, log_info, log_warn};
use std::collections::HashSet;
use std::sync::atomic::Ordering;

// 恢复已提交的 WAL，核验重放结果并重建派生索引。

impl Server {
    /// 重放残留 WAL：检查点之后的已提交组重放，未提交组丢弃
    pub(super) fn recover_wal(&self) -> std::io::Result<()> {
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
        // 小缓存可在一批行中途刷盘。仅凭唯一身份和完整内容跳过已写行。
        if let WalOp::InsertBatch { table, rows } = op
            && rows.len() > 1
            && rows.iter().all(|row| row_key(row, "id").is_some())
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
                    table: table.clone(),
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
}
