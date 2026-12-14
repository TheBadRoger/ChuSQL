use super::*;

// 删列、隐藏列与在线整理。

/// 删列不改堆字节，重启后不再暴露该列
#[test]
fn drop_column_keeps_heap_bytes_and_hides_values_after_restart()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"items","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"},{"name":"age","ty":"int"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"items","rows":[{"id":1,"name":"old","age":20},{"id":2,"name":"secret","age":30}]}),
    )?;
    for column in ["name", "age"] {
        request_ok(
            &c,
            serde_json::json!({"method":"create_index","table":"items","column":column}),
        )?;
    }
    let heap = data.path().join("databases/main/items.db");
    let before = std::fs::read(&heap)?;
    request_ok(
        &c,
        serde_json::json!({"method":"drop_column","table":"items","column":"name"}),
    )?;
    assert_eq!(
        std::fs::read(&heap)?,
        before,
        "DROP COLUMN must not rewrite heap pages"
    );
    drop(c);
    let c = start_server_in(data.path());
    for request in [
        serde_json::json!({"method":"scan","table":"items"}),
        serde_json::json!({"method":"range_by_index","table":"items","column":"age","lo":0}),
    ] {
        let result: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
        assert_eq!(
            result["rows"],
            serde_json::json!([{"id":1,"age":20},{"id":2,"age":30}])
        );
    }
    let lookup: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"lookup_by_index","table":"items","column":"id","key":1}"#,
    ))?;
    assert_eq!(lookup["rows"], serde_json::json!([{"id":1,"age":20}]));
    let schema: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"describe_table","table":"items"}"#))?;
    assert_eq!(schema["row_count"], 2);
    assert!(
        schema["columns"]
            .as_array()
            .unwrap()
            .iter()
            .all(|col| col["name"] != "name")
    );
    assert!(
        schema["stats"]
            .as_array()
            .unwrap()
            .iter()
            .all(|col| col["name"] != "name")
    );
    let bad: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"insert","table":"items","row":{"id":3,"name":"resurrect"}}"#,
    ))?;
    assert_eq!(bad["status"], "error");
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":3,"age":40}}),
    )?;
    Ok(())
}

/// 隐藏列的 WAL 重放两次幂等，且不动堆文件
#[test]
fn hidden_column_wal_replays_twice_without_touching_heap() -> Result<(), Box<dyn std::error::Error>>
{
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"secret":"old"}}),
    )?;
    drop(c);
    let heap = data.path().join("databases/main/items.db");
    let mut compacted: Option<Vec<u8>> = None;
    for round in 0..2 {
        let wal = Wal::new(data.path().join("databases/main/wal.log"));
        let op = WalOp::HideColumn {
            table: "items".into(),
            column: "secret".into(),
            schema_version: None,
        };
        wal.truncate()?;
        wal.append(&op)?;
        assert_eq!(wal.read()?, Some(op));
        assert!(std::fs::metadata(wal.path())?.len() < 100);
        drop(wal);
        let c = start_server_in(data.path());
        let result: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
        assert_eq!(result["rows"], serde_json::json!([{"id":1}]));
        let after = std::fs::read(&heap)?;
        assert!(
            !after.windows(6).any(|w| w == &b"secret"[..]),
            "启动整理要把隐藏列的字节清掉"
        );
        if round == 1 {
            assert_eq!(
                Some(after.clone()),
                compacted,
                "整理过的表第二次启动不该再重写"
            );
        }
        compacted = Some(after);
        assert_eq!(
            std::fs::metadata(data.path().join("databases/main/wal.log"))?.len(),
            0
        );
        drop(c);
    }
    Ok(())
}

/// 删列失败时保留 WAL，重启后补做并放行
#[test]
fn hidden_column_failure_preserves_wal_until_recovery() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"secret":"old"}}),
    )?;
    let index = data.path().join("databases/main/items.secret.idx");
    std::fs::create_dir(&index)?;
    let failed: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"drop_column","table":"items","column":"secret"}"#,
    ))?;
    assert_eq!(failed["status"], "error");
    assert!(std::fs::metadata(data.path().join("databases/main/wal.log"))?.len() > 0);
    let blocked: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"insert","table":"items","row":{"id":2}}"#,
    ))?;
    assert_eq!(blocked["status"], "error");
    assert!(
        blocked["message"]
            .as_str()
            .unwrap()
            .contains("recovery required")
    );
    drop(c);
    std::fs::remove_dir(index)?;
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":1}]));
    Ok(())
}

/// 删带索引的列会连索引文件一起删掉
#[test]
fn drop_column_with_a_live_index_removes_the_index_file() -> Result<(), Box<dyn std::error::Error>>
{
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"code":7}}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_index","table":"items","column":"code"}),
    )?;
    let index = data.path().join("databases/main/items.code.idx");
    assert!(index.is_file(), "index file exists after create_index");

    let dropped: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"drop_column","table":"items","column":"code"}"#,
    ))?;
    assert_eq!(
        dropped["status"], "ok",
        "drop_column with a live index: {dropped}"
    );
    assert!(!index.exists(), "index file is removed");

    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":1}]));
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":2}}),
    )?;
    Ok(())
}

/// 整理表会重写页面，清掉隐藏列字节
#[test]
fn compact_reclaims_hidden_column_bytes() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    for id in 1..=3 {
        request_ok(
            &c,
            serde_json::json!({"method":"insert","table":"items","row":{"id":id,"secret":"padding","note":"n"}}),
        )?;
    }
    request_ok(
        &c,
        serde_json::json!({"method":"drop_column","table":"items","column":"secret"}),
    )?;
    let heap = data.path().join("databases/main/items.db");
    assert!(
        std::fs::read(&heap)?
            .windows(6)
            .any(|w| w == &b"secret"[..]),
        "fast path keeps the bytes"
    );

    request_ok(&c, serde_json::json!({"method":"compact","table":"items"}))?;
    let heap = active_heap(data.path(), "items")?;
    assert!(
        !std::fs::read(&heap)?
            .windows(6)
            .any(|w| w == &b"secret"[..]),
        "compaction rewrites the pages"
    );
    assert_eq!(
        std::fs::metadata(data.path().join("databases/main/wal.log"))?.len(),
        0
    );

    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(
        rows["rows"],
        serde_json::json!([{"id":1,"note":"n"},{"id":2,"note":"n"},{"id":3,"note":"n"}])
    );
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":4,"note":"x"}}),
    )?;
    drop(c);
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(
        rows["rows"].as_array().map(Vec::len),
        Some(4),
        "rows survive compaction: {}",
        rows
    );
    Ok(())
}

/// 启动时自动整理带隐藏列的表
#[test]
fn startup_compaction_reclaims_dropped_columns() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"secret":"padding"}}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"drop_column","table":"items","column":"secret"}),
    )?;
    let heap = data.path().join("databases/main/items.db");
    assert!(
        std::fs::read(&heap)?
            .windows(6)
            .any(|w| w == &b"secret"[..])
    );
    drop(c);

    let c = start_server_in(data.path());
    assert!(
        !std::fs::read(&heap)?
            .windows(6)
            .any(|w| w == &b"secret"[..]),
        "startup must compact tables that still carry hidden columns"
    );
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":1}]));
    Ok(())
}

/// 没有隐藏列时整理表只原地回收页内空间
#[test]
fn compact_defragments_pages_without_dropped_columns() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let pad = "p".repeat(200);
    for id in 1..=5 {
        request_ok(
            &c,
            serde_json::json!({"method":"insert","table":"items","row":{"id":id,"note":pad}}),
        )?;
    }
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":6,"note":"doomed-row-marker"}}),
    )?;
    for id in 7..=11 {
        request_ok(
            &c,
            serde_json::json!({"method":"insert","table":"items","row":{"id":id,"note":pad}}),
        )?;
    }
    request_ok(
        &c,
        serde_json::json!({"method":"delete_keys","table":"items","keys":[6]}),
    )?;

    let heap = data.path().join("databases/main/items.db");
    assert!(
        std::fs::read(&heap)?
            .windows(17)
            .any(|w| w == &b"doomed-row-marker"[..]),
        "删行只留墓碑，字节还在页里"
    );
    request_ok(&c, serde_json::json!({"method":"compact","table":"items"}))?;
    let heap = active_heap(data.path(), "items")?;
    assert!(
        !std::fs::read(&heap)?
            .windows(17)
            .any(|w| w == &b"doomed-row-marker"[..]),
        "原地整理要把墓碑字节收掉"
    );
    assert_eq!(
        std::fs::metadata(data.path().join("databases/main/wal.log"))?.len(),
        0
    );

    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(
        rows["rows"].as_array().map(Vec::len),
        Some(10),
        "rows survive compaction: {}",
        rows
    );
    Ok(())
}

/// 删列同时摘掉索引与行内该格
#[test]
fn drop_column_removes_column_index_and_values() {
    let (c, _data) = start_server();

    for (id, code, note) in [(1, 5001, "a"), (2, 5002, "b")] {
        let req = format!(
            r#"{{"method":"insert","table":"drop_t","row":{{"id":{},"code":{},"note":"{}"}}}}"#,
            id, code, note
        );
        send(&c, &req);
    }
    let r = send(
        &c,
        r#"{"method":"create_index","table":"drop_t","column":"code"}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "create_index: {}", r);

    let r = send(
        &c,
        r#"{"method":"drop_column","table":"drop_t","column":"code"}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "drop_column: {}", r);

    let r = send(&c, r#"{"method":"describe_table","table":"drop_t"}"#);
    assert!(
        !r.contains(r#""name":"code""#),
        "code column should be gone: {}",
        r
    );
    assert!(
        r.contains(r#""name":"note""#),
        "note column should still be there: {}",
        r
    );
    assert!(
        !r.contains(r#""column":"code""#),
        "index on code should be gone: {}",
        r
    );

    let r = send(&c, r#"{"method":"scan","table":"drop_t"}"#);
    assert!(
        r.contains(r#""note":"a""#),
        "row should still be there: {}",
        r
    );
    assert!(
        !r.contains(r#""code""#),
        "row should no longer carry code: {}",
        r
    );

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"drop_t","column":"code","key":5001}"#,
    );
    assert!(r.contains(r#""status":"no_index""#), "{}", r);

    let r = send(&c, r#"{"method":"describe_table","table":"drop_t"}"#);
    assert!(
        r.contains(r#""row_count":2"#),
        "row count should still be 2: {}",
        r
    );

    let r = send(
        &c,
        r#"{"method":"drop_column","table":"drop_t","column":"id"}"#,
    );
    assert!(
        r.contains(r#""status":"error""#),
        "the built-in id column must not be dropped: {}",
        r
    );
    let r = send(
        &c,
        r#"{"method":"drop_column","table":"drop_t","column":"nope"}"#,
    );
    assert!(
        r.contains(r#""status":"error""#),
        "a missing column should error: {}",
        r
    );
}

/// 跨页整理缩小堆文件并重建全部索引位置
#[test]
fn compact_packs_survivors_across_pages_and_reopens() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let rows: Vec<_> = (1..=40)
        .map(|id| serde_json::json!({"id":id,"secret":format!("key{id:03}"),"pad":"x".repeat(if id % 4 == 0 { 10000 } else { 300 })}))
        .collect();
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"items","rows":rows}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_index","table":"items","column":"secret"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"delete_keys","table":"items","keys":(1..=40).filter(|n| n % 5 != 0).collect::<Vec<_>>()}),
    )?;
    let path = data.path().join("databases/main/items.db");
    let before = std::fs::metadata(&path)?.len();
    let expected: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    request_ok(&c, serde_json::json!({"method":"compact","table":"items"}))?;
    let migrated = active_heap(data.path(), "items")?;
    assert_ne!(migrated, path);
    assert!(!path.exists());
    assert!(std::fs::metadata(&migrated)?.len() < before);
    let after: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(after, expected);
    drop(c);
    let c = start_server_in(data.path());
    for id in (5..=40).step_by(5) {
        let found: serde_json::Value = serde_json::from_str(&send(&c, &serde_json::json!({"method":"lookup_by_index","table":"items","column":"secret","key":format!("key{id:03}")}).to_string()))?;
        assert_eq!(found["rows"], serde_json::json!([rows[(id - 1) as usize]]));
    }
    Ok(())
}
