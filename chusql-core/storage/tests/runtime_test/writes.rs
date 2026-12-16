use super::*;

// 写入、事务、唯一性与持久化前的边界检查。

/// 按事务最终状态检查外键，失败不改写任何文件
#[test]
fn foreign_keys_guard_the_entire_group() -> Result<(), Box<dyn std::error::Error>> {
    use serde_json::json;
    let (c, data) = start_server();
    request_ok(
        &c,
        json!({"method":"create_table","table":"p","columns":[
        {"name":"id","ty":"int","primary_key":true}]}),
    )?;
    request_ok(
        &c,
        json!({"method":"create_table","table":"c","columns":[
        {"name":"id","ty":"int"},{"name":"pid","ty":"int","references":["p","id",false]}]}),
    )?;
    request_ok(
        &c,
        json!({"method":"apply_transaction","ops":[
            {"op":"upsert","table":"c","rows":[{"id":10,"pid":1}]},
            {"op":"upsert","table":"p","rows":[{"id":1}]}
        ]}),
    )?;
    let directory = data.path().join("databases/main");
    let before = persisted_files(&directory)?;
    for invalid in [
        json!({"method":"drop_table","table":"p"}),
        json!({"method":"delete_keys","table":"p","keys":[1]}),
        json!({"method":"apply_transaction","ops":[
            {"op":"upsert","table":"p","rows":[{"id":2}]},
            {"op":"upsert","table":"c","rows":[{"id":11,"pid":3}]}
        ]}),
    ] {
        let rejected = send(&c, &invalid.to_string());
        assert!(rejected.contains("foreign key"), "{rejected}");
        assert_eq!(persisted_files(&directory)?, before);
    }
    request_ok(
        &c,
        json!({"method":"apply_transaction","ops":[
            {"op":"delete","table":"p","ids":[1]},
            {"op":"delete","table":"c","ids":[10]}
        ]}),
    )?;
    drop(c);
    let copy = start_server_in(data.path());
    for table in ["p", "c"] {
        let scan = send(&copy, &json!({"method":"scan","table":table}).to_string());
        assert_eq!(
            serde_json::from_str::<serde_json::Value>(&scan)?["rows"],
            json!([])
        );
    }
    Ok(())
}

/// 多级级联在末级受限时不发布部分写集
#[test]
fn restricted_cascade_is_atomic_with_and_without_indexes() -> Result<(), Box<dyn std::error::Error>>
{
    use serde_json::json;
    let (c, data) = start_server();
    request_ok(
        &c,
        json!({"method":"create_table","table":"p","columns":[{"name":"id","ty":"int","primary_key":true}]}),
    )?;
    for (table, parent, cascade) in [("c", "p", true), ("g", "c", true), ("r", "g", false)] {
        request_ok(
            &c,
            json!({"method":"create_table","table":table,"columns":[
            {"name":"id","ty":"int","primary_key":true},
            {"name":"pid","ty":"int","references":[parent,"id",cascade]}]}),
        )?;
    }
    request_ok(
        &c,
        json!({"method":"apply_transaction","ops":[
            {"op":"upsert","table":"p","rows":[{"id":1},{"id":2}]},
            {"op":"upsert","table":"c","rows":[{"id":10,"pid":1},{"id":11,"pid":1},{"id":12,"pid":2}]},
            {"op":"upsert","table":"g","rows":[{"id":20,"pid":11},{"id":21,"pid":12}]},
            {"op":"upsert","table":"r","rows":[{"id":30,"pid":20}]}
        ]}),
    )?;
    let directory = data.path().join("databases/main");
    let delete = json!({"method":"delete_keys","table":"p","keys":[1]});
    for indexed in [false, true] {
        if indexed {
            for table in ["c", "g", "r"] {
                request_ok(
                    &c,
                    json!({"method":"create_index","table":table,"column":"pid"}),
                )?;
            }
        }
        let before = persisted_files(&directory)?;
        let denied = send(&c, &delete.to_string());
        assert!(denied.contains("r.pid references g.id"), "{denied}");
        assert_eq!(persisted_files(&directory)?, before);
    }
    request_ok(&c, json!({"method":"delete_keys","table":"r","keys":[30]}))?;
    request_ok(&c, delete)?;
    drop(c);
    let reopened = start_server_in(data.path());
    for (table, rows) in [
        ("p", json!([{"id":2}])),
        ("c", json!([{"id":12,"pid":2}])),
        ("g", json!([{"id":21,"pid":12}])),
        ("r", json!([])),
    ] {
        let scan = send(
            &reopened,
            &json!({"method":"scan","table":table}).to_string(),
        );
        assert_eq!(
            serde_json::from_str::<serde_json::Value>(&scan)?["rows"],
            rows
        );
    }
    Ok(())
}

/// 保存文件名和内容以核对拒绝写入时的目录状态
fn persisted_files(
    directory: &std::path::Path,
) -> std::io::Result<std::collections::BTreeMap<std::ffi::OsString, Vec<u8>>> {
    std::fs::read_dir(directory)?
        .map(|entry| {
            let entry = entry?;
            Ok((entry.file_name(), std::fs::read(entry.path())?))
        })
        .collect()
}

/// 所有写入入口拒绝非法字段名且不发布事务
#[test]
fn write_requests_reject_invalid_column_names() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let original = serde_json::json!({"id":1,"name":"old"});
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":original}),
    )?;
    let directory = data.path().join("databases/main");
    let before = persisted_files(&directory)?;
    let columns = serde_json::json!([{"name":"id","ty":"int"},{"name":"name","ty":"str"}]);
    for name in [
        "", "../bad", "a.b", "a/b", "a\\b", "a-b", " bad", "坏列", "\0",
    ] {
        let mut row = serde_json::json!({"id":2});
        row[name] = serde_json::json!("bad field");
        for request in [
            serde_json::json!({"method":"insert","table":"items","row":row}),
            serde_json::json!({"method":"insert_batch","table":"items","rows":[{"id":3},row]}),
            serde_json::json!({"method":"replace_all","table":"items","rows":[row]}),
            serde_json::json!({"method":"replace_schema","table":"items","columns":columns,"rows":[row]}),
            serde_json::json!({"method":"apply_transaction","ops":[
                {"op":"delete","table":"items","ids":[1]},
                {"op":"upsert","table":"items","rows":[row]}
            ]}),
            serde_json::json!({"method":"apply_transaction","ops":[
                {"op":"delete","table":"items","ids":[1]},
                {"op":"replace","table":"items","rows":[row]}
            ]}),
        ] {
            let rejected: serde_json::Value =
                serde_json::from_str(&send(&c, &request.to_string()))?;
            assert_eq!(rejected["status"], "error", "{name:?}: {rejected}");
            assert!(
                rejected["message"]
                    .as_str()
                    .unwrap_or("")
                    .contains("invalid column name"),
                "{rejected}"
            );
            let after = persisted_files(&directory)?;
            assert!(
                after == before,
                "invalid field name changed persisted files"
            );
        }
    }
    let valid =
        serde_json::json!({"id":2,"_note_2":"正文 ../a\\b\0", "payload":{"a/b":"nested value"}});
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":valid}),
    )?;
    drop(c);
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    let mut expected_original = original;
    expected_original["_note_2"] = serde_json::Value::Null;
    let mut expected_valid = valid;
    expected_valid["name"] = serde_json::Value::Null;
    assert_eq!(
        rows["rows"],
        serde_json::json!([expected_original, expected_valid])
    );
    Ok(())
}

/// 新名称校验不阻断旧日志重放及原始读取
#[test]
fn legacy_column_names_remain_recoverable() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1}}),
    )?;
    drop(c);

    let directory = data.path().join("databases/main");
    let legacy: chusql_core_storage::protocol::Row =
        serde_json::from_value(serde_json::json!({"id":2,"old.name":"legacy"}))?;
    Wal::new(directory.join("wal.log")).append_group(&[WalOp::Insert {
        table: "items".into(),
        row: legacy.clone(),
    }])?;
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(
        rows["rows"],
        serde_json::json!([{"id":1,"old.name":null},legacy])
    );
    let rejected = send(
        &c,
        r#"{"method":"replace_schema","table":"items","columns":[{"name":"id","ty":"int"}],"rows":[]}"#,
    );
    assert!(
        rejected.contains("invalid legacy column name"),
        "{rejected}"
    );
    let preserved: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(preserved, rows);
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":3,"name":"valid"}}),
    )?;
    assert_eq!(std::fs::metadata(directory.join("wal.log"))?.len(), 0);
    Ok(())
}

/// 列出已建的表
#[test]
fn list_tables_returns_created_tables() {
    let (c, _data) = start_server();

    send(&c, r#"{"method":"insert","table":"users","row":{"id":1}}"#);
    send(&c, r#"{"method":"insert","table":"orders","row":{"id":1}}"#);

    let r = send(&c, r#"{"method":"list_tables"}"#);
    assert!(r.contains("users"), "got {}", r);
    assert!(r.contains("orders"), "got {}", r);
}

/// 整表替换只剩新行
#[test]
fn replace_all_replaces_rows() {
    let (c, _data) = start_server();

    send(
        &c,
        r#"{"method":"insert","table":"users","row":{"id":1,"name":"Alice"}}"#,
    );
    send(
        &c,
        r#"{"method":"insert","table":"users","row":{"id":2,"name":"Bob"}}"#,
    );

    let r = send(
        &c,
        r#"{"method":"replace_all","table":"users","rows":[{"id":9,"name":"Zoe"}]}"#,
    );
    assert!(
        r.contains(r#""status":"ok""#),
        "replace_all response: {}",
        r
    );

    let r = send(&c, r#"{"method":"scan","table":"users"}"#);
    assert!(r.contains("Zoe"), "got {}", r);
    assert!(!r.contains("Alice"), "old row should be gone: {}", r);
}

/// 批量插入一次全进
#[test]
fn insert_batch_writes_all_rows() {
    let (c, _data) = start_server();

    let r = send(
        &c,
        r#"{"method":"insert_batch","table":"batch_t","rows":[{"id":1,"name":"A"},{"id":2,"name":"B"},{"id":3,"name":"C"}]}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "batch: {}", r);

    let r = send(&c, r#"{"method":"scan","table":"batch_t"}"#);
    assert!(
        r.contains("A") && r.contains("B") && r.contains("C"),
        "scan: {}",
        r
    );

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"batch_t","key":2}"#,
    );
    assert!(r.contains("B"), "index after batch: {}", r);
}

/// 行级删除：行没了、索引条目也没了、别人不受影响
#[test]
fn delete_keys_removes_row_and_index_entry() {
    let (c, _data) = start_server();

    for (id, name) in [(1, "Alice"), (2, "Bob"), (3, "Carol")] {
        let req = format!(
            r#"{{"method":"insert","table":"del_t","row":{{"id":{},"name":"{}"}}}}"#,
            id, name
        );
        send(&c, &req);
    }

    let r = send(&c, r#"{"method":"delete_keys","table":"del_t","keys":[2]}"#);
    assert!(r.contains(r#""status":"ok""#), "delete: {}", r);

    let r = send(&c, r#"{"method":"scan","table":"del_t"}"#);
    assert!(!r.contains("Bob"), "row should be gone: {}", r);
    assert!(
        r.contains("Alice") && r.contains("Carol"),
        "others stay: {}",
        r
    );

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"del_t","key":2}"#,
    );
    assert!(
        r.contains(r#""rows":[]"#),
        "index entry should be gone: {}",
        r
    );

    let r = send(
        &c,
        r#"{"method":"insert","table":"del_t","row":{"id":2,"name":"Bob2"}}"#,
    );
    assert!(
        r.contains(r#""status":"ok""#),
        "id 2 should be insertable again: {}",
        r
    );
}

/// 事务提交：一批写操作在同一个请求里落地
#[test]
fn apply_transaction_lands_upserts_and_deletes_together() {
    let (c, _data) = start_server();

    for (id, name) in [(1, "Alice"), (2, "Bob")] {
        let req = format!(
            r#"{{"method":"insert","table":"txn_t","row":{{"id":{},"name":"{}"}}}}"#,
            id, name
        );
        send(&c, &req);
    }

    let batch = r#"{"method":"apply_transaction","ops":[
        {"op":"delete","table":"txn_t","ids":[1]},
        {"op":"upsert","table":"txn_t","rows":[{"id":3,"name":"Carol"}]}
    ]}"#;
    let r = send(&c, batch);
    assert!(r.contains(r#""status":"ok""#), "batch: {}", r);

    let r = send(&c, r#"{"method":"scan","table":"txn_t"}"#);
    assert!(!r.contains("Alice"), "deleted row should be gone: {}", r);
    assert!(
        r.contains("Bob") && r.contains("Carol"),
        "kept and added rows: {}",
        r
    );

    for line in [
        r#"{"method":"apply_transaction","ops":[{"op":"upsert","table":"__system_users","rows":[{"id":1}]}]}"#,
        r#"{"method":"apply_transaction","ops":[{"op":"delete","table":"../evil","ids":[1]}]}"#,
    ] {
        let r = send(&c, line);
        assert!(
            r.contains(r#""status":"error""#),
            "bad op rejected: {} -> {}",
            line,
            r
        );
    }

    // 没有整数 id 的表用整表替换提交
    let r = send(
        &c,
        r#"{"method":"insert","table":"txn_no_id","row":{"name":"old"}}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "insert: {}", r);
    let replace = r#"{"method":"apply_transaction","ops":[{"op":"replace","table":"txn_no_id","rows":[{"name":"only"}]}]}"#;
    let r = send(&c, replace);
    assert!(r.contains(r#""status":"ok""#), "replace: {}", r);
    let r = send(&c, r#"{"method":"scan","table":"txn_no_id"}"#);
    assert!(
        r.contains("only") && !r.contains("old"),
        "replaced rows: {}",
        r
    );
}

/// 旧布局仍按单页和原键长拒绝超限写入
#[test]
fn legacy_layout_keeps_write_limits() -> Result<(), Box<dyn std::error::Error>> {
    use serde_json::json;
    let data = tempfile::tempdir()?;
    let path = write_config(data.path());
    let config = std::fs::read_to_string(&path)?;
    std::fs::write(
        &path,
        format!("{config}[page]\nsize = 4096\n[btree]\norder = 4\n"),
    )?;
    let c = open_storage(&path);
    bootstrap(&c);
    request_ok(
        &c,
        json!({"method":"insert","table":"items","row":{"id":1,"secret":"x".repeat(128)}}),
    )?;
    request_ok(
        &c,
        json!({"method":"create_index","table":"items","column":"secret"}),
    )?;
    let directory = data.path().join("databases/main");
    let before = persisted_files(&directory)?;
    for (value, reason) in [
        (json!("界".repeat(43)), "index key is 129 bytes"),
        (json!("x".repeat(4096)), "tuple too large"),
        (json!(["ab", "c"]), "unsupported composite index key"),
    ] {
        let request = json!({"method":"insert","table":"items","row":{"id":2,"secret":value}});
        assert!(send(&c, &request.to_string()).contains(reason));
        assert!(persisted_files(&directory)? == before);
    }
    Ok(())
}

/// 超长写入不提交日志、不改数据且可继续使用
#[test]
fn oversized_writes_are_rejected_before_commit() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let original = serde_json::json!({"id":1,"secret":"old"});
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":original}),
    )?;
    let directory = data.path().join("databases/main");
    let before = persisted_files(&directory)?;
    let oversized =
        serde_json::json!({"id":2,"secret":"x".repeat(chusql_core_storage::heap::MAX_ROW_BYTES)});
    let valid = serde_json::json!({"id":3,"secret":"pending"});
    let columns = serde_json::json!([{"name":"id","ty":"int"},{"name":"secret","ty":"str"}]);
    let requests = [
        serde_json::json!({"method":"insert","table":"items","row":oversized}),
        serde_json::json!({"method":"insert_batch","table":"items","rows":[valid,oversized]}),
        serde_json::json!({"method":"replace_all","table":"items","rows":[valid,oversized]}),
        serde_json::json!({"method":"replace_schema","table":"items","columns":columns,"rows":[valid,oversized]}),
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"delete","table":"items","ids":[1]},
            {"op":"upsert","table":"items","rows":[valid]},
            {"op":"upsert","table":"items","rows":[oversized]}
        ]}),
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"replace","table":"items","rows":[valid,oversized]}
        ]}),
    ];
    for request in requests {
        let result: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
        assert_eq!(result["status"], "error", "{result}");
        assert!(
            result["message"]
                .as_str()
                .unwrap_or("")
                .contains("tuple too large"),
            "{result}"
        );
        let after = persisted_files(&directory)?;
        assert!(after == before, "rejected write changed persisted files");
        let rows: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
        assert_eq!(rows["rows"], serde_json::json!([original]), "{rows}");
        let indexed: serde_json::Value = serde_json::from_str(&send(
            &c,
            r#"{"method":"lookup_by_index","table":"items","column":"id","key":1}"#,
        ))?;
        assert_eq!(indexed["rows"], serde_json::json!([original]), "{indexed}");
    }
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":valid}),
    )?;
    drop(c);
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([original, valid]));
    Ok(())
}

/// 超长索引键在提交前拒绝且不影响后续读写
#[test]
fn oversized_index_keys_are_rejected_before_commit() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let original = serde_json::json!({"id":1,"secret":"old"});
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":original}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_index","table":"items","column":"secret"}),
    )?;
    let directory = data.path().join("databases/main");
    let before = persisted_files(&directory)?;
    let oversized = serde_json::json!({"id":2,"secret":"界".repeat(341) + "xx"});
    let valid = serde_json::json!({"id":3,"secret":"界".repeat(341) + "x"});
    for request in [
        serde_json::json!({"method":"insert","table":"items","row":oversized}),
        serde_json::json!({"method":"insert_batch","table":"items","rows":[valid,oversized]}),
        serde_json::json!({"method":"replace_all","table":"items","rows":[valid,oversized]}),
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"delete","table":"items","ids":[1]},
            {"op":"upsert","table":"items","rows":[valid,oversized]}
        ]}),
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"replace","table":"items","rows":[valid,oversized]}
        ]}),
    ] {
        let result: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
        assert_eq!(result["status"], "error", "{result}");
        assert!(
            result["message"]
                .as_str()
                .unwrap_or("")
                .contains("index key is 1025 bytes"),
            "{result}"
        );
        let after = persisted_files(&directory)?;
        assert!(after == before, "rejected write changed persisted files");
        let indexed: serde_json::Value = serde_json::from_str(&send(
            &c,
            r#"{"method":"lookup_by_index","table":"items","column":"secret","key":"old"}"#,
        ))?;
        assert_eq!(indexed["rows"], serde_json::json!([original]), "{indexed}");
    }
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":valid}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":4,"secret":null}}),
    )?;
    drop(c);
    let c = start_server_in(data.path());
    let indexed: serde_json::Value = serde_json::from_str(&send(&c,
        &serde_json::json!({"method":"lookup_by_index","table":"items","column":"secret","key":valid["secret"]}).to_string()))?;
    assert_eq!(indexed["rows"], serde_json::json!([valid]));
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(
        rows["rows"],
        serde_json::json!([original,valid,{"id":4,"secret":null}])
    );
    Ok(())
}

/// 建索引拒绝超长旧值且结构替换可移除索引
#[test]
fn oversized_existing_keys_do_not_commit_index_creation() -> Result<(), Box<dyn std::error::Error>>
{
    let (c, data) = start_server();
    let original = serde_json::json!({"id":1,"secret":"x".repeat(1025)});
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":original}),
    )?;
    let directory = data.path().join("databases/main");
    let wal = std::fs::read(directory.join("wal.log"))?;
    let checkpoint = std::fs::read(directory.join("wal.checkpoint"))?;
    let catalog = std::fs::read(directory.join("catalog.json"))?;
    let rejected: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"create_index","table":"items","column":"secret"}"#,
    ))?;
    assert_eq!(rejected["status"], "error", "{rejected}");
    assert!(
        rejected["message"]
            .as_str()
            .unwrap_or("")
            .contains("index key is 1025 bytes"),
        "{rejected}"
    );
    assert_eq!(std::fs::read(directory.join("wal.log"))?, wal);
    assert_eq!(std::fs::read(directory.join("wal.checkpoint"))?, checkpoint);
    assert_eq!(std::fs::read(directory.join("catalog.json"))?, catalog);
    assert!(!directory.join("items.secret.idx").exists());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([original]));
    request_ok(
        &c,
        serde_json::json!({"method":"replace_all","table":"items","rows":[{"id":1,"secret":"short"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_index","table":"items","column":"secret"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"replace_schema","table":"items",
        "columns":[{"name":"id","ty":"int"},{"name":"secret","ty":"str"}],"rows":[original]}),
    )?;
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([original]));
    assert!(!directory.join("items.secret.idx").exists());
    Ok(())
}

/// 重复身份键在提交前拒绝且不会发布半批数据
#[test]
fn duplicate_ids_are_rejected_before_commit() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let original = serde_json::json!({"id":1,"secret":"old"});
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":original}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"other","row":{"id":1}}),
    )?;
    let directory = data.path().join("databases/main");
    let before = persisted_files(&directory)?;
    for request in [
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"secret":"duplicate"}}),
        serde_json::json!({"method":"insert","table":"items","row":{"id":1.0}}),
        serde_json::json!({"method":"insert_batch","table":"items","rows":[{"id":2},{"id":1}]}),
        serde_json::json!({"method":"insert_batch","table":"items","rows":[{"id":2},{"id":2.0}]}),
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"delete","table":"other","ids":[1]},
            {"op":"upsert","table":"items","rows":[{"id":2}]},
            {"op":"upsert","table":"items","rows":[{"id":2.0}]}
        ]}),
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"replace","table":"items","rows":[{"id":3}]},
            {"op":"upsert","table":"items","rows":[{"id":3}]}
        ]}),
    ] {
        let rejected: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
        assert_eq!(rejected["status"], "error", "{rejected}");
        assert!(
            rejected["message"]
                .as_str()
                .unwrap_or("")
                .contains("duplicate value on the id index"),
            "{rejected}"
        );
        let after = persisted_files(&directory)?;
        assert!(after == before, "duplicate input changed persisted files");
        let rows: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
        assert_eq!(rows["rows"], serde_json::json!([original]), "{rows}");
    }
    request_ok(
        &c,
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"delete","table":"items","ids":[1,1]},
            {"op":"upsert","table":"items","rows":[{"id":1,"secret":"new"}]},
            {"op":"replace","table":"other","rows":[]},
            {"op":"upsert","table":"other","rows":[{"id":1}]}
        ]}),
    )?;
    drop(c);
    let c = start_server_in(data.path());
    let rows: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"lookup_by_index","table":"items","column":"id","key":1}"#,
    ))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":1,"secret":"new"}]));
    Ok(())
}

/// 预检保留旧重复键及每次删除首行的语义
#[test]
fn id_preflight_preserves_replacement_and_delete_order() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    let legacy = serde_json::json!([{"id":1,"secret":"first"},{"id":1,"secret":"second"}]);
    request_ok(
        &c,
        serde_json::json!({"method":"replace_all","table":"items","rows":legacy}),
    )?;
    let rejected: serde_json::Value = serde_json::from_str(&send(
        &c,
        &serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"delete","table":"items","ids":[1,1]},
            {"op":"upsert","table":"items","rows":[{"id":1}]}
        ]})
        .to_string(),
    ))?;
    assert_eq!(rejected["status"], "error", "{rejected}");
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], legacy, "{rows}");
    request_ok(
        &c,
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"delete","table":"items","ids":[1]},
            {"op":"delete","table":"items","ids":[1]},
            {"op":"upsert","table":"items","rows":[{"id":1}]},
            {"op":"replace","table":"items","rows":[{"secret":"no id"},{"id":null}]},
            {"op":"upsert","table":"items","rows":[{"id":1}]}
        ]}),
    )?;
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(
        rows["rows"],
        serde_json::json!([{"secret":"no id"},{"id":null},{"id":1}])
    );
    Ok(())
}

/// 扩列版本耗尽在提交前拒绝且不封闭数据写入
#[test]
fn schema_expansion_is_validated_before_commit() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let original = serde_json::json!({"id":1,"secret":"old"});
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":original}),
    )?;
    drop(c);

    let directory = data.path().join("databases/main");
    let catalog_path = directory.join("catalog.json");
    let mut catalog: serde_json::Value = serde_json::from_slice(&std::fs::read(&catalog_path)?)?;
    catalog["tables"]["items"]["schema_version"] = serde_json::json!(u64::MAX - 1);
    std::fs::write(&catalog_path, serde_json::to_vec(&catalog)?)?;
    let c = start_server_in(data.path());
    let a = serde_json::json!({"id":2,"added_a":"a"});
    let b = serde_json::json!({"id":3,"added_b":"b"});
    let columns = catalog["tables"]["items"]["columns"].clone();
    let before = persisted_files(&directory)?;
    for request in [
        serde_json::json!({"method":"insert_batch","table":"items","rows":[a,b]}),
        serde_json::json!({"method":"replace_all","table":"items","rows":[a,b]}),
        serde_json::json!({"method":"replace_schema","table":"items","columns":columns,"rows":[a,b]}),
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"delete","table":"items","ids":[1]},
            {"op":"upsert","table":"items","rows":[a]},
            {"op":"upsert","table":"items","rows":[b]}
        ]}),
        serde_json::json!({"method":"apply_transaction","ops":[
            {"op":"replace","table":"items","rows":[a,b]}
        ]}),
    ] {
        let rejected: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
        assert_eq!(rejected["status"], "error", "{rejected}");
        assert!(
            rejected["message"]
                .as_str()
                .unwrap_or("")
                .contains("catalog schema version exhausted"),
            "{rejected}"
        );
        let after = persisted_files(&directory)?;
        assert!(
            after == before,
            "rejected schema expansion changed persisted files"
        );
        let rows: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
        assert_eq!(rows["rows"], serde_json::json!([original]), "{rows}");
    }
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":2,"added_a":"a","added_b":"b"}}),
    )?;
    let at_limit: serde_json::Value = serde_json::from_slice(&std::fs::read(&catalog_path)?)?;
    assert_eq!(at_limit["tables"]["items"]["schema_version"], u64::MAX);
    let before = persisted_files(&directory)?;
    let rejected: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"insert","table":"items","row":{"id":3,"added_c":"c"}}"#,
    ))?;
    assert!(
        rejected["message"]
            .as_str()
            .unwrap_or("")
            .contains("catalog schema version exhausted"),
        "{rejected}"
    );
    let after = persisted_files(&directory)?;
    assert!(
        after == before,
        "rejected expansion at the limit changed persisted files"
    );
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":3,"secret":"valid","untyped":null}}),
    )?;
    let catalog: serde_json::Value = serde_json::from_slice(&std::fs::read(&catalog_path)?)?;
    assert_eq!(catalog["tables"]["items"]["schema_version"], u64::MAX);
    assert!(
        !catalog["tables"]["items"]["columns"]
            .as_array()
            .unwrap()
            .iter()
            .any(|column| column["name"] == "untyped")
    );
    drop(c);
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"].as_array().unwrap().len(), 3);
    Ok(())
}
