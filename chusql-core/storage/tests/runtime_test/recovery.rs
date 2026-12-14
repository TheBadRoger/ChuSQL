use super::*;

// 模拟提交、检查点和索引恢复中断。

/// 检查点失败封闭请求并在重启恢复
#[test]
fn checkpoint_failure_requires_recovery_and_preserves_committed_rows()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"checkpointed","columns":[{"name":"id","ty":"int"}]}),
    )?;
    let pending = data.path().join("databases/main/wal.checkpoint.pending");
    std::fs::create_dir(&pending)?;
    let row = serde_json::json!({"id":1,"note":"跨页".repeat(2000)});
    let failed = send(
        &c,
        &serde_json::json!({"method":"insert","table":"checkpointed","row":row}).to_string(),
    );
    assert!(failed.contains("error"), "{failed}");
    assert!(send(&c, r#"{"method":"scan","table":"checkpointed"}"#).contains("recovery required"));
    assert!(std::fs::metadata(data.path().join("databases/main/wal.log"))?.len() > 0);
    drop(c);
    std::fs::remove_dir(pending)?;
    for _ in 0..2 {
        let c = start_server_in(data.path());
        let rows: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"checkpointed"}"#))?;
        assert!(rows["rows"] == serde_json::json!([row]));
    }
    Ok(())
}

/// 版本增量失败保留已提交日志并可重复恢复
#[test]
fn mvcc_delta_failure_requires_recovery_and_replays_commit()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"items","columns":[{"name":"id","ty":"int"}]}),
    )?;
    let path = data.path().join("databases/main/mvcc.delta");
    let previous = std::fs::read(&path)?;
    std::fs::remove_file(&path)?;
    std::fs::create_dir(&path)?;
    let failed = send(&c, r#"{"method":"insert","table":"items","row":{"id":1}}"#);
    assert!(failed.contains("error"), "{failed}");
    assert!(send(&c, r#"{"method":"scan","table":"items"}"#).contains("recovery required"));
    assert!(data.path().join("databases/main/wal.log").metadata()?.len() > 0);
    drop(c);
    std::fs::remove_dir(&path)?;
    std::fs::write(&path, previous)?;
    for _ in 0..2 {
        let c = start_server_in(data.path());
        let rows: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
        assert_eq!(rows["rows"], serde_json::json!([{"id":1}]));
        drop(c);
    }
    Ok(())
}

/// 应用失败封闭读写并重放完整提交组
#[test]
fn committed_apply_failures_require_recovery() -> Result<(), Box<dyn std::error::Error>> {
    for operation in [
        serde_json::json!({"method":"create_table","table":"created","columns":[{"name":"id","ty":"int"}]}),
        serde_json::json!({"method":"replace_all","table":"items","rows":[{"id":2}]}),
        serde_json::json!({"method":"apply_transaction","ops":[{"op":"delete","table":"items","ids":[1]},{"op":"replace","table":"items","rows":[{"id":2}]}]}),
    ] {
        let (c, data) = start_server();
        request_ok(
            &c,
            serde_json::json!({"method":"create_table","table":"items","columns":[{"name":"id","ty":"int"}]}),
        )?;
        request_ok(
            &c,
            serde_json::json!({"method":"insert","table":"items","row":{"id":1}}),
        )?;
        let directory = data.path().join("databases/main");
        let checkpoint = std::fs::read(directory.join("wal.checkpoint"))?;
        let pending = directory.join("catalog.json.pending");
        std::fs::create_dir(&pending)?;
        let failed = send(&c, &operation.to_string());
        assert!(failed.contains("error"), "{operation}: {failed}");
        for request in [
            r#"{"method":"scan","table":"items"}"#,
            r#"{"method":"insert","table":"items","row":{"id":3}}"#,
        ] {
            let blocked = send(&c, request);
            assert!(blocked.contains("recovery required"), "{blocked}");
        }
        assert_eq!(std::fs::read(directory.join("wal.checkpoint"))?, checkpoint);
        assert!(std::fs::metadata(directory.join("wal.log"))?.len() > 0);
        drop(c);
        std::fs::remove_dir(pending)?;
        let c = start_server_in(data.path());
        let table = if operation["method"] == "create_table" {
            "created"
        } else {
            "items"
        };
        let result: serde_json::Value = serde_json::from_str(&send(
            &c,
            &serde_json::json!({"method":"scan","table":table}).to_string(),
        ))?;
        let expected = if table == "created" {
            serde_json::json!([])
        } else {
            serde_json::json!([{"id":2}])
        };
        assert_eq!(result["rows"], expected, "{operation}");
        assert_eq!(std::fs::metadata(directory.join("wal.log"))?.len(), 0);
        drop(c);
    }
    Ok(())
}

/// 首帧撕裂恢复后新日志仍可重放
#[test]
fn torn_first_frame_is_removed_before_new_writes() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"torn","columns":[{"name":"id","ty":"int"}]}),
    )?;
    drop(c);
    std::fs::write(data.path().join("databases/main/wal.log"), [20, 0, 0, 0, 1])?;
    let c = start_server_in(data.path());
    assert_eq!(
        std::fs::metadata(data.path().join("databases/main/wal.log"))?.len(),
        0
    );
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"torn","row":{"id":1}}),
    )?;
    drop(c);
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"torn"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":1}]));
    Ok(())
}

/// 标记已落盘、数据未改的崩溃现场：重启重放并推进检查点
#[test]
fn committed_group_replays_after_restart() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"secret":"old"}}),
    )?;
    drop(c);

    let mut added = std::collections::HashMap::new();
    added.insert("id".to_string(), serde_json::json!(2));
    added.insert("secret".to_string(), serde_json::json!("new"));
    let group = vec![
        WalOp::InsertBatch {
            table: "items".into(),
            rows: vec![added.clone()],
        },
        WalOp::DeleteKeys {
            table: "items".into(),
            keys: vec![1],
        },
    ];
    let wal = Wal::new(data.path().join("databases/main/wal.log"));
    let commit_lsn = wal.append_group(&group)?;
    drop(wal);

    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":2,"secret":"new"}]));
    assert_eq!(
        std::fs::metadata(data.path().join("databases/main/wal.log"))?.len(),
        0
    );
    let checkpoint = std::fs::read(data.path().join("databases/main/wal.checkpoint"))?;
    assert_eq!(checkpoint.len(), 8, "检查点要落盘");
    assert_eq!(
        u64::from_le_bytes(checkpoint[..8].try_into()?),
        commit_lsn,
        "检查点记到提交 LSN"
    );
    Ok(())
}

/// 长行批量写到一半时按已提交日志补齐余行
#[test]
fn partially_flushed_overflow_batch_reopens_once() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::heap::HeapTable;
    use chusql_core_storage::protocol::Row;
    use chusql_core_storage::wal::{Wal, WalOp};
    use serde_json::json;
    let (c, data) = start_server();
    request_ok(
        &c,
        json!({"method":"insert","table":"items","row":{"id":1,"secret":"old"}}),
    )?;
    drop(c);
    let dir = data.path().join("databases/main");
    let rows: Vec<Row> = serde_json::from_value(json!([
        {"id":2,"secret":"字".repeat(4000)},
        {"id":3,"secret":"末".repeat(3000)}
    ]))?;
    Wal::new(dir.join("wal.log")).append_group(&[WalOp::InsertBatch {
        table: "items".into(),
        rows: rows.clone(),
    }])?;
    let mut heap = HeapTable::open(dir.join("items.db"), 4096, 1)?;
    heap.insert_row(&rows[0])?;
    heap.flush()?;
    drop(heap);
    for _ in 0..2 {
        let c = start_server_in(data.path());
        let result: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
        assert!(result["rows"] == json!([{"id":1,"secret":"old"},rows[0],rows[1]]));
    }
    Ok(())
}

/// 没有提交标记的记录组在重启时整组丢掉
#[test]
fn uncommitted_group_is_discarded_on_restart() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"secret":"old"}}),
    )?;
    drop(c);

    let mut lost = std::collections::HashMap::new();
    lost.insert("id".to_string(), serde_json::json!(2));
    lost.insert("secret".to_string(), serde_json::json!("lost".repeat(4096)));
    let wal = Wal::new(data.path().join("databases/main/wal.log"));
    wal.append(&WalOp::InsertBatch {
        table: "items".into(),
        rows: vec![lost.clone()],
    })?;
    wal.append(&WalOp::InsertBatch {
        table: "items".into(),
        rows: vec![lost],
    })?;
    drop(wal);

    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":1,"secret":"old"}]));
    assert_eq!(
        std::fs::metadata(data.path().join("databases/main/wal.log"))?.len(),
        0
    );
    Ok(())
}

/// 建表操作进了 WAL 后，重启按提交组把表重建出来
#[test]
fn create_table_replays_after_restart() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::protocol::SchemaColumn;
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    drop(c);

    let group = vec![WalOp::CreateTable {
        object_id: None,
        table: "m4_create".into(),
        columns: vec![
            SchemaColumn {
                name: "id".into(),
                ty: "int".into(),
                ..Default::default()
            },
            SchemaColumn {
                name: "note".into(),
                ty: "text".into(),
                ..Default::default()
            },
        ],
    }];
    let wal = Wal::new(data.path().join("databases/main/wal.log"));
    let commit_lsn = wal.append_group(&group)?;
    drop(wal);

    let c = start_server_in(data.path());
    let schema: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"m4_create"}"#,
    ))?;
    assert_eq!(schema["status"], "schema", "{schema}");
    assert_eq!(schema["columns"][1]["name"], "note", "{schema}");
    assert!(
        data.path().join("databases/main/m4_create.db").exists(),
        "建表要落数据文件"
    );
    let checkpoint = std::fs::read(data.path().join("databases/main/wal.checkpoint"))?;
    assert_eq!(u64::from_le_bytes(checkpoint[..8].try_into()?), commit_lsn);
    Ok(())
}

/// 删表操作进了 WAL 后，重启把表和数据文件一起清掉
#[test]
fn drop_table_replays_after_restart() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"m4_drop","columns":[{"name":"id","ty":"int"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"m4_drop","row":{"id":1}}),
    )?;
    drop(c);

    let wal = Wal::new(data.path().join("databases/main/wal.log"));
    wal.append_group(&[WalOp::DropTable {
        table: "m4_drop".into(),
    }])?;
    drop(wal);

    let c = start_server_in(data.path());
    let schema: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"m4_drop"}"#,
    ))?;
    assert_eq!(schema["status"], "error", "{schema}");
    let left: Vec<String> = std::fs::read_dir(data.path().join("databases/main"))?
        .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
        .collect();
    assert!(
        !data.path().join("databases/main/m4_drop.db").exists(),
        "数据文件要删掉，现存 {left:?}"
    );
    assert!(
        !data.path().join("databases/main/m4_drop.idx").exists(),
        "id 索引要删掉，现存 {left:?}"
    );
    Ok(())
}

/// 建索引操作进了 WAL 后，重启补建索引文件
#[test]
fn create_index_replays_after_restart() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"m4_idx","columns":[{"name":"id","ty":"int"},{"name":"note","ty":"text"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"m4_idx","row":{"id":1,"note":"a"}}),
    )?;
    drop(c);

    let wal = Wal::new(data.path().join("databases/main/wal.log"));
    wal.append_group(&[WalOp::CreateIndex {
        table: "m4_idx".into(),
        column: "note".into(),
    }])?;
    drop(wal);

    let c = start_server_in(data.path());
    let schema: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"describe_table","table":"m4_idx"}"#))?;
    assert_eq!(schema["status"], "schema", "{schema}");
    let indexed = |schema: &serde_json::Value, column: &str| {
        schema["indexes"]
            .as_array()
            .map(|list| list.iter().any(|i| i["column"] == column))
            .unwrap_or(false)
    };
    assert!(indexed(&schema, "note"), "{schema}");
    assert!(
        data.path().join("databases/main/m4_idx.note.idx").exists(),
        "索引文件要建出来"
    );
    let found: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"lookup_by_index","table":"m4_idx","column":"note","key":"a"}"#,
    ))?;
    assert_eq!(
        found["rows"],
        serde_json::json!([{"id":1,"note":"a"}]),
        "{found}"
    );
    Ok(())
}

/// 删索引操作进了 WAL 后，重启清掉索引定义和文件
#[test]
fn drop_index_replays_after_restart() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"m4_didx","columns":[{"name":"id","ty":"int"},{"name":"note","ty":"text"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_index","table":"m4_didx","column":"note"}),
    )?;
    drop(c);

    let wal = Wal::new(data.path().join("databases/main/wal.log"));
    wal.append_group(&[WalOp::DropIndex {
        table: "m4_didx".into(),
        column: "note".into(),
    }])?;
    drop(wal);

    let c = start_server_in(data.path());
    let schema: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"m4_didx"}"#,
    ))?;
    assert_eq!(schema["status"], "schema", "{schema}");
    let columns: Vec<&str> = schema["indexes"]
        .as_array()
        .map(|list| list.iter().filter_map(|i| i["column"].as_str()).collect())
        .unwrap_or_default();
    assert_eq!(columns, vec!["id"], "{schema}");
    assert!(
        !data.path().join("databases/main/m4_didx.note.idx").exists(),
        "索引文件要删掉"
    );
    Ok(())
}

/// 已生效的建表记录重启时被跳过，不报恢复失败
#[test]
fn already_applied_create_table_is_skipped_on_restart() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::protocol::SchemaColumn;
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"m4_done","columns":[{"name":"id","ty":"int"}]}),
    )?;
    drop(c);

    let wal = Wal::new(data.path().join("databases/main/wal.log"));
    wal.append_group(&[WalOp::CreateTable {
        object_id: None,
        table: "m4_done".into(),
        columns: vec![SchemaColumn {
            name: "id".into(),
            ty: "int".into(),
            ..Default::default()
        }],
    }])?;
    drop(wal);

    let c = start_server_in(data.path());
    let schema: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"m4_done"}"#,
    ))?;
    assert_eq!(schema["status"], "schema", "{schema}");
    assert_eq!(
        std::fs::metadata(data.path().join("databases/main/wal.log"))?.len(),
        0
    );
    Ok(())
}

/// 检查点跟着每组提交走，LSN 跨重启不回头
#[test]
fn checkpoint_advances_and_lsn_survives_restart() -> Result<(), Box<dyn std::error::Error>> {
    let checkpoint = |data: &tempfile::TempDir| -> Result<u64, Box<dyn std::error::Error>> {
        let bytes = std::fs::read(data.path().join("databases/main/wal.checkpoint"))?;
        Ok(u64::from_le_bytes(bytes[..8].try_into()?))
    };

    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"m6_seq","columns":[{"name":"id","ty":"int"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"m6_seq","row":{"id":1}}),
    )?;
    drop(c);
    let first = checkpoint(&data)?;
    assert!(first > 0, "提交后检查点要前进: {first}");

    // 重启后接着写，新的 LSN 必须落在检查点之后
    let c = start_server_in(data.path());
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"m6_seq","row":{"id":2}}),
    )?;
    let second = checkpoint(&data)?;
    assert!(
        second > first,
        "重启后 LSN 要接着检查点走: {second} vs {first}"
    );

    // 数据都在，日志本身是空的：每组提交后就按边界截掉了
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"m6_seq"}"#))?;
    assert_eq!(rows["rows"].as_array().map(Vec::len), Some(2), "{rows}");
    assert_eq!(
        std::fs::metadata(data.path().join("databases/main/wal.log"))?.len(),
        0
    );
    Ok(())
}

/// 残缺索引不阻断已提交整表日志恢复
#[test]
fn committed_replace_recovers_with_incomplete_index() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"secret":"old"}}),
    )?;
    drop(c);
    let directory = data.path().join("databases/main");
    let replacement: Vec<chusql_core_storage::protocol::Row> =
        serde_json::from_value(serde_json::json!([{"id":2,"secret":"new"}]))?;
    Wal::new(directory.join("wal.log")).append_group(&[WalOp::ReplaceAll {
        table: "items".into(),
        rows: replacement,
    }])?;
    let index = directory.join("items.idx");
    let mut bytes = std::fs::read(&index)?;
    bytes[10..18].copy_from_slice(&99_u64.to_le_bytes());
    std::fs::write(&index, bytes)?;
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":2,"secret":"new"}]));
    let found: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"lookup_by_index","table":"items","column":"id","key":2}"#,
    ))?;
    assert_eq!(found["rows"], rows["rows"]);
    Ok(())
}
