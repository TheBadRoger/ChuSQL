use super::Server;
use super::maintenance::finish_system_publish;
use crate::catalog::Catalog;
use crate::config::Config;
use crate::heap::{DUPLICATE_ID, HeapTable};
use crate::protocol::{Request, Response, Row, StorageOp};
use crate::wal::WalOp;
use serde_json::json;
use std::collections::HashMap;
use std::sync::Arc;
use std::sync::Barrier;
use std::sync::atomic::Ordering;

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
            server.publish_changed_mvcc(csn, &ops, &[(table.clone(), deleted)])?;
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
            let (token, rows, current) = reopened.mvcc.begin(reopened.catalog_schemas(), false)?;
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
    let rows: Vec<Row> = serde_json::from_value(json!([{"name":"b"},{"name":"a"},{"name":"b"}]))?;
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
