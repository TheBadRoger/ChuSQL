use super::Server;
use crate::config::Config;
use crate::protocol::Row;
use crate::wal::WalOp;
use serde_json::json;
use std::io::Result;
use std::sync::atomic::Ordering;

// 在同一批追加的各个落盘边界重开，核对重复行、索引和快照。

/// 准备两条无身份键的重复行及其二级索引
fn duplicates(row: &Row) -> Result<(tempfile::TempDir, Config, Server)> {
    let directory = tempfile::tempdir()?;
    let config = Config {
        data_dir: directory.path().into(),
        pool_size: 1,
        ..Config::default()
    };
    let server = Server::new(config.clone())?;
    server.write_via_wal(WalOp::InsertBatch {
        table: "items".into(),
        rows: vec![row.clone(); 2],
    })?;
    server.write_via_wal(WalOp::CreateIndex {
        table: "items".into(),
        column: "code".into(),
    })?;
    Ok((directory, config, server))
}

/// 连续重开两次核对行序、命中数和提交点
fn check_reopens(config: &Config, expected: &[Row], csn: u64) -> Result<()> {
    for _ in 0..2 {
        let server = Server::new(config.clone())?;
        server.recover_wal()?;
        server.with_existing_table("items", |heap| {
            assert!(heap.scan()? == expected, "unexpected heap rows");
            assert_eq!(heap.get_all_by_column_key("code", 7)?.len(), expected.len());
            Ok(())
        })?;
        let (token, rows, current) = server.mvcc.begin(server.catalog_schemas(), false)?;
        assert_eq!(current, csn);
        assert!(rows[0].1 == expected, "unexpected snapshot rows");
        server.mvcc.finish(&token)?;
        assert_eq!(server.wal.read_checkpoint()?, Some(csn));
        assert!(server.wal.read_all()?.records.is_empty());
    }
    Ok(())
}

/// 仅写完操作帧不能把一批追加当成旧版单条提交
#[test]
fn uncommitted_duplicate_batch_is_discarded() -> Result<()> {
    let row: Row = serde_json::from_value(json!({"code":7}))?;
    let (_directory, config, server) = duplicates(&row)?;
    let checkpoint = server.mvcc.csn()?;
    server.wal.append_group(&[WalOp::InsertBatch {
        table: "items".into(),
        rows: vec![row.clone(); 3],
    }])?;
    let log = std::fs::read(server.wal.path())?;
    let first_end = 4 + u32::from_le_bytes(log[..4].try_into().unwrap()) as usize;
    server.wal.truncate_to(first_end)?;
    drop(server);
    check_reopens(&config, &[row.clone(), row], checkpoint)
}

/// 每写完一行以及发布版本和检查点后模拟中断
#[test]
fn committed_duplicate_batch_recovers_each_prefix() -> Result<()> {
    let row: Row = serde_json::from_value(json!({"code":7,"text":"same"}))?;
    let long: Row = serde_json::from_value(json!({"code":7,"text":"长".repeat(4000)}))?;
    for batch in [vec![row.clone(); 3], vec![row.clone(), long, row.clone()]] {
        for stage in 0..=6 {
            let (_directory, config, server) = duplicates(&row)?;
            let ops = [WalOp::InsertBatch {
                table: "items".into(),
                rows: batch.clone(),
            }];
            let csn = server.wal.append_group(&ops)?;
            server.page_lsn.store(csn, Ordering::Release);
            server.with_existing_table("items", |heap| {
                heap.insert_rows(&batch[..stage.min(3)])?;
                heap.flush()
            })?;
            if stage >= 4 {
                server.publish_changed_mvcc(csn, &ops, &[])?;
            }
            if stage >= 5 {
                server.wal.write_checkpoint(csn)?;
            }
            if stage >= 6 {
                server.wal.truncate_before(csn)?;
            }
            drop(server);
            let mut expected = vec![row.clone(); 2];
            expected.extend_from_slice(&batch);
            check_reopens(&config, &expected, csn)?;
        }
    }
    Ok(())
}

/// 重放发布版本后再中断，旧版有提交帧的组仍只追加一次
#[test]
fn legacy_appends_survive_interrupted_replay() -> Result<()> {
    let row: Row = serde_json::from_value(json!({"code":7}))?;
    let (directory, config, server) = duplicates(&row)?;
    server.wal.append(&WalOp::Insert {
        table: "items".into(),
        row: row.clone(),
    })?;
    server.wal.append(&WalOp::InsertBatch {
        table: "items".into(),
        rows: vec![row.clone(); 2],
    })?;
    server.wal.append(&WalOp::Commit)?;
    let csn = server.wal.read_all()?.records.last().unwrap().0;
    let pending = directory.path().join("wal.checkpoint.pending");
    std::fs::create_dir(&pending)?;
    drop(server);
    let interrupted = Server::new(config.clone())?;
    assert!(interrupted.recover_wal().is_err());
    assert_eq!(interrupted.mvcc.csn()?, csn);
    assert_eq!(interrupted.wal.read_all()?.records.len(), 3);
    drop(interrupted);
    std::fs::remove_dir(pending)?;
    check_reopens(&config, &vec![row; 5], csn)
}

/// 无键行与身份键删除同组时按原顺序合并
#[test]
fn unkeyed_append_after_delete_preserves_order() -> Result<()> {
    let row: Row = serde_json::from_value(json!({"code":7}))?;
    let (_directory, config, server) = duplicates(&row)?;
    let keyed: Row = serde_json::from_value(json!({"id":1,"code":7}))?;
    server.write_via_wal(WalOp::Insert {
        table: "items".into(),
        row: keyed.clone(),
    })?;
    let ops = [
        WalOp::DeleteKeys {
            table: "items".into(),
            keys: vec![1],
        },
        WalOp::InsertBatch {
            table: "items".into(),
            rows: vec![row.clone(), keyed.clone(), row.clone()],
        },
    ];
    let csn = server.wal.append_group(&ops)?;
    server.page_lsn.store(csn, Ordering::Release);
    server.apply_op(&ops[0], &mut Vec::new())?;
    server.flush_op_tables(&ops[0])?;
    drop(server);
    let mut expected = vec![row.clone(); 3];
    expected.extend([keyed, row]);
    check_reopens(&config, &expected, csn)
}

/// 旧日志缺少基线或已写前缀不匹配时保留恢复材料
#[test]
fn ambiguous_append_keeps_heap_log_and_checkpoint() -> Result<()> {
    for missing in [false, true] {
        let row: Row = serde_json::from_value(json!({"code":7}))?;
        let (directory, config, server) = duplicates(&row)?;
        let checkpoint = server.wal.read_checkpoint()?;
        server.wal.append(&WalOp::InsertBatch {
            table: "items".into(),
            rows: vec![row; 3],
        })?;
        server.wal.append(&WalOp::Commit)?;
        let log = std::fs::read(server.wal.path())?;
        if !missing {
            let other = serde_json::from_value(json!({"code":8}))?;
            server.with_existing_table("items", |heap| heap.insert_row(&other))?;
        }
        drop(server);
        if missing {
            for file in ["mvcc.json", "mvcc.delta"] {
                let path = directory.path().join(file);
                if path.try_exists()? {
                    std::fs::remove_file(path)?;
                }
            }
        }
        let path = directory.path().join("items.db");
        let before = std::fs::read(&path)?;
        let reopened = Server::new(config)?;
        let err = reopened.recover_wal().unwrap_err();
        assert!(err.to_string().contains(if missing {
            "missing MVCC boundary"
        } else {
            "conflicts with stored prefix"
        }));
        assert_eq!(reopened.wal.read_checkpoint()?, checkpoint);
        assert_eq!(std::fs::read(reopened.wal.path())?, log);
        assert_eq!(std::fs::read(path)?, before);
    }
    Ok(())
}
