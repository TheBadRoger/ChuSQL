use super::*;

// 检查索引点查、范围、统计信息和重启。

/// 按 id 查（列名走默认值 `id`，老客户端不用改）
#[test]
fn insert_then_lookup_by_index() {
    let (c, _data) = start_server();

    for (id, name) in [(1, "Alice"), (2, "Bob"), (3, "Carol")] {
        let req = format!(
            r#"{{"method":"insert","table":"idx_users","row":{{"id":{},"name":"{}"}}}}"#,
            id, name
        );
        let r = send(&c, &req);
        assert!(r.contains(r#""status":"ok""#), "insert: {}", r);
    }

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"idx_users","key":2}"#,
    );
    assert!(r.contains("Bob"), "lookup: {}", r);

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"idx_users","key":99}"#,
    );
    assert!(r.contains(r#""rows":[]"#), "miss: {}", r);
}

/// 整值浮点与整数是同一个索引键
#[test]
fn integral_float_uses_the_same_index_key() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"float_id","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"float_id","row":{"id":7,"name":"A"}}),
    )?;

    let found: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"lookup_by_index","table":"float_id","key":7.0}"#,
    ))?;
    assert_eq!(
        found["rows"],
        serde_json::json!([{"id":7,"name":"A"}]),
        "lookup by 7.0: {}",
        found
    );

    let dup: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"insert","table":"float_id","row":{"id":7.0,"name":"B"}}"#,
    ))?;
    assert_eq!(dup["status"], "error", "7.0 must clash with 7: {}", dup);
    assert!(
        dup["message"]
            .as_str()
            .unwrap_or("")
            .contains("duplicate value on the id index"),
        "got: {}",
        dup
    );
    Ok(())
}

/// 给第二列建索引后能按那一列查
#[test]
fn create_index_on_secondary_column() {
    let (c, _data) = start_server();

    for (id, code) in [(1, 5001), (2, 5002), (3, 5003)] {
        let req = format!(
            r#"{{"method":"insert","table":"sec_t","row":{{"id":{},"code":{}}}}}"#,
            id, code
        );
        send(&c, &req);
    }

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"sec_t","column":"code","key":5002}"#,
    );
    assert!(r.contains(r#""status":"no_index""#), "got: {}", r);

    let r = send(
        &c,
        r#"{"method":"create_index","table":"sec_t","column":"code"}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "create_index: {}", r);

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"sec_t","column":"code","key":5002}"#,
    );
    assert!(r.contains(r#""id":2"#), "lookup by code: {}", r);

    send(
        &c,
        r#"{"method":"insert","table":"sec_t","row":{"id":4,"code":5004}}"#,
    );
    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"sec_t","column":"code","key":5004}"#,
    );
    assert!(r.contains(r#""id":4"#), "lookup new row: {}", r);

    let r = send(&c, r#"{"method":"describe_table","table":"sec_t"}"#);
    assert!(r.contains(r#""column":"code""#), "describe: {}", r);

    let r = send(
        &c,
        r#"{"method":"drop_index","table":"sec_t","column":"code"}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "drop_index: {}", r);
    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"sec_t","column":"code","key":5002}"#,
    );
    assert!(r.contains(r#""status":"no_index""#), "after drop: {}", r);
}

/// 重复值列能建索引，删一行不影响另一行；id 仍唯一
#[test]
fn create_index_accepts_duplicate_values() {
    let (c, _data) = start_server();

    send(
        &c,
        r#"{"method":"insert","table":"dup_t","row":{"id":1,"age":30}}"#,
    );
    send(
        &c,
        r#"{"method":"insert","table":"dup_t","row":{"id":2,"age":30}}"#,
    );
    send(
        &c,
        r#"{"method":"insert","table":"dup_t","row":{"id":3,"age":41}}"#,
    );

    let r = send(
        &c,
        r#"{"method":"create_index","table":"dup_t","column":"age"}"#,
    );
    assert!(
        r.contains(r#""status":"ok""#),
        "duplicate values are allowed: {}",
        r
    );

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"dup_t","column":"age","key":30}"#,
    );
    assert!(
        r.contains(r#""id":1"#) && r.contains(r#""id":2"#),
        "both rows come back: {}",
        r
    );
    assert!(!r.contains(r#""id":3"#), "only matching rows: {}", r);

    let r = send(&c, r#"{"method":"delete_keys","table":"dup_t","keys":[1]}"#);
    assert!(r.contains(r#""status":"ok""#), "delete: {}", r);
    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"dup_t","column":"age","key":30}"#,
    );
    assert!(
        !r.contains(r#""id":1"#) && r.contains(r#""id":2"#),
        "only the deleted entry goes away: {}",
        r
    );

    let r = send(
        &c,
        r#"{"method":"insert","table":"dup_t","row":{"id":2,"age":99}}"#,
    );
    assert!(
        r.contains(r#""status":"error""#),
        "the id index stays unique: {}",
        r
    );
}

/// 重启修复统计并保持点查范围结果
#[test]
fn restart_rebuilds_stale_stats_without_changing_index_results()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let rows: Vec<serde_json::Value> = (0..160)
        .map(|id| serde_json::json!({"id":id,"v":id}))
        .collect();
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"rebuilt","rows":rows}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_index","table":"rebuilt","column":"v"}),
    )?;
    let point: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"lookup_by_index","table":"rebuilt","column":"v","key":80}"#,
    ))?;
    let range: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"range_by_index","table":"rebuilt","column":"v","lo":80,"hi":89}"#,
    ))?;
    let scan: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"rebuilt"}"#))?;
    drop(c);
    let path = data.path().join("databases/main/catalog.json");
    let mut catalog: serde_json::Value = serde_json::from_slice(&std::fs::read(&path)?)?;
    catalog["tables"]["rebuilt"]["row_count"] = serde_json::json!(9999);
    catalog["tables"]["rebuilt"]["stats"] = serde_json::json!({});
    std::fs::write(&path, serde_json::to_vec(&catalog)?)?;
    let c = start_server_in(data.path());
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(
            &c,
            r#"{"method":"lookup_by_index","table":"rebuilt","column":"v","key":80}"#
        ))?,
        point
    );
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(
            &c,
            r#"{"method":"range_by_index","table":"rebuilt","column":"v","lo":80,"hi":89}"#
        ))?,
        range
    );
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(
            &c,
            r#"{"method":"scan","table":"rebuilt"}"#
        ))?,
        scan
    );
    let schema: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"rebuilt"}"#,
    ))?;
    assert_eq!(schema["row_count"], 160);
    let stat = schema["stats"]
        .as_array()
        .unwrap()
        .iter()
        .find(|stat| stat["name"] == "v")
        .unwrap();
    assert_eq!(
        stat["hist"],
        serde_json::json!([
            10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 10
        ])
    );
    Ok(())
}

/// 数据字典里的统计：不同值个数
#[test]
fn stats_report_distinct_values() {
    let (c, _data) = start_server();

    for (id, age) in [(1, 30), (2, 30), (3, 41)] {
        let req = format!(
            r#"{{"method":"insert","table":"stat_t","row":{{"id":{},"age":{}}}}}"#,
            id, age
        );
        send(&c, &req);
    }

    let r = send(&c, r#"{"method":"describe_table","table":"stat_t"}"#);
    assert!(r.contains(r#""row_count":3"#), "row_count: {}", r);
    assert!(
        r.contains(r#""name":"age","distinct":2"#),
        "age has 2 distinct values: {}",
        r
    );
    assert!(
        r.contains(r#""name":"id","distinct":3"#),
        "id has 3 distinct values: {}",
        r
    );
    assert!(
        r.contains(r#""name":"age","distinct":2,"capped":false,"lo":30.0,"hi":41.0"#),
        "age carries a histogram range: {}",
        r
    );

    send(
        &c,
        r#"{"method":"delete_keys","table":"stat_t","keys":[1]}"#,
    );
    let r = send(&c, r#"{"method":"describe_table","table":"stat_t"}"#);
    assert!(r.contains(r#""row_count":2"#), "after delete: {}", r);
    assert!(
        r.contains(r#""name":"age","distinct":2"#),
        "remaining ages are still 30 and 41: {}",
        r
    );
}

/// 重开服务后索引仍在
#[test]
fn lookup_survives_reopen() {
    let data = tempfile::tempdir().unwrap();

    {
        let c = start_server_in(data.path());
        for (id, name) in [(1, "Alice"), (2, "Bob"), (3, "Carol")] {
            let req = format!(
                r#"{{"method":"insert","table":"persist","row":{{"id":{},"name":"{}"}},"key":{}}}"#,
                id, name, id
            );
            send(&c, &req);
        }
    }

    let c = start_server_in(data.path());

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"persist","key":2}"#,
    );
    assert!(r.contains("Bob"), "persist lookup: {}", r);
}

/// 字符串列也能建索引并按键点查
#[test]
fn string_index_lookup_in_process() {
    let (c, _data) = start_server();

    send(
        &c,
        r#"{"method":"insert","table":"sidx","row":{"id":1,"name":"alice"}}"#,
    );
    send(
        &c,
        r#"{"method":"insert","table":"sidx","row":{"id":2,"name":"bob"}}"#,
    );

    let r = send(
        &c,
        r#"{"method":"create_index","table":"sidx","column":"name"}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "string column index: {}", r);

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"sidx","column":"name","key":"bob"}"#,
    );
    assert!(r.contains(r#""id":2"#), "string lookup: {}", r);

    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"sidx","column":"name","key":"dave"}"#,
    );
    assert!(r.contains(r#""rows":[]"#), "miss: {}", r);

    let r = send(
        &c,
        r#"{"method":"insert","table":"sidx","row":{"id":3,"name":"alice"}}"#,
    );
    assert!(
        r.contains(r#""status":"ok""#),
        "duplicate string value is allowed on a secondary index: {}",
        r
    );
    let r = send(
        &c,
        r#"{"method":"lookup_by_index","table":"sidx","column":"name","key":"alice"}"#,
    );
    assert!(
        r.contains(r#""id":1"#) && r.contains(r#""id":3"#),
        "both rows come back: {}",
        r
    );
}

/// 范围扫描走索引，两端可开可闭，没索引回 no_index
#[test]
fn range_scan_in_process() {
    let (c, _data) = start_server();

    for (id, code) in [(1, 100), (2, 200), (3, 300), (4, 400)] {
        let req = format!(
            r#"{{"method":"insert","table":"rng","row":{{"id":{},"code":{}}}}}"#,
            id, code
        );
        send(&c, &req);
    }
    let r = send(
        &c,
        r#"{"method":"create_index","table":"rng","column":"code"}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "create_index: {}", r);

    let codes = |line: &str| -> Vec<i64> {
        let value: serde_json::Value = serde_json::from_str(line).unwrap();
        let mut out: Vec<i64> = value["rows"]
            .as_array()
            .map(|rows| rows.iter().filter_map(|row| row["code"].as_i64()).collect())
            .unwrap_or_default();
        out.sort_unstable();
        out
    };

    let r = send(
        &c,
        r#"{"method":"range_by_index","table":"rng","column":"code","lo":200,"hi":400}"#,
    );
    assert_eq!(codes(&r), vec![200, 300, 400], "closed bounds: {}", r);

    let r = send(
        &c,
        r#"{"method":"range_by_index","table":"rng","column":"code","lo":200,"lo_inclusive":false,"hi":400,"hi_inclusive":false}"#,
    );
    assert_eq!(codes(&r), vec![300], "open bounds: {}", r);

    let r = send(
        &c,
        r#"{"method":"range_by_index","table":"rng","column":"code","lo":300}"#,
    );
    assert_eq!(codes(&r), vec![300, 400], "lower bound only: {}", r);

    let r = send(
        &c,
        r#"{"method":"range_by_index","table":"rng","column":"code","hi":200}"#,
    );
    assert_eq!(codes(&r), vec![100, 200], "upper bound only: {}", r);

    let r = send(
        &c,
        r#"{"method":"range_by_index","table":"rng","column":"nope"}"#,
    );
    assert!(
        r.contains(r#""status":"no_index""#),
        "unindexed column: {}",
        r
    );
}

/// 字符串列按字节序范围扫描
#[test]
fn string_range_scan_in_process() {
    let (c, _data) = start_server();

    for (id, name) in [(1, "alice"), (2, "bob"), (3, "carol"), (4, "dave")] {
        let req = format!(
            r#"{{"method":"insert","table":"srng","row":{{"id":{},"name":"{}"}}}}"#,
            id, name
        );
        send(&c, &req);
    }
    let r = send(
        &c,
        r#"{"method":"create_index","table":"srng","column":"name"}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "create_index: {}", r);

    let names = |line: &str| -> Vec<String> {
        let value: serde_json::Value = serde_json::from_str(line).unwrap();
        let mut out: Vec<String> = value["rows"]
            .as_array()
            .map(|rows| {
                rows.iter()
                    .filter_map(|row| row["name"].as_str().map(str::to_string))
                    .collect()
            })
            .unwrap_or_default();
        out.sort();
        out
    };

    let r = send(
        &c,
        r#"{"method":"range_by_index","table":"srng","column":"name","lo":"b","hi":"carol"}"#,
    );
    assert_eq!(
        names(&r),
        vec!["bob".to_string(), "carol".to_string()],
        "{}",
        r
    );

    let r = send(
        &c,
        r#"{"method":"range_by_index","table":"srng","column":"name","lo":"carol","lo_inclusive":false}"#,
    );
    assert_eq!(names(&r), vec!["dave".to_string()], "{}", r);
}
