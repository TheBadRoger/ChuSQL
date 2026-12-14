use super::*;

// 十进制、内置类型和领域约束。

/// 定点写入检查舍入和整批原子拒绝
#[test]
fn decimal_writes_enforce_precision_before_wal() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"amounts","columns":[{"name":"id","ty":"int"},{"name":"value","ty":"decimal(4,2)"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"amounts","row":{"id":1,"value":99.994}}),
    )?;
    let snapshot = send(&c, r#"{"method":"scan","table":"amounts"}"#);
    let rows: serde_json::Value = serde_json::from_str(&snapshot)?;
    assert_eq!(rows["rows"][0]["value"], serde_json::json!(99.99));
    let checkpoint = std::fs::read(data.path().join("databases/main/wal.checkpoint"))?;
    for value in [99.995, -99.995, 100.0] {
        let response = send(&c, &serde_json::json!({"method":"insert_batch","table":"amounts","rows":[{"id":2,"value":1.2},{"id":3,"value":value}]}).to_string());
        assert!(response.contains("exceeds precision"), "{response}");
        let remaining: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"amounts"}"#))?;
        assert_eq!(remaining, rows);
        assert_eq!(
            std::fs::read(data.path().join("databases/main/wal.checkpoint"))?,
            checkpoint
        );
    }
    let invalid = send(&c, &serde_json::json!({"method":"create_table","table":"invalid","columns":[{"name":"value","ty":"decimal(2,3)"}]}).to_string());
    assert!(invalid.contains("invalid decimal"), "{invalid}");
    Ok(())
}

/// 定点舍入和大整数索引在重启后保持一致
#[test]
fn decimal_integer_bits_and_rounding_survive_restart() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"precise_inputs","columns":[{"name":"id","ty":"int"},{"name":"whole","ty":"decimal(21,2)"},{"name":"rounded","ty":"decimal(4,2)"}]}),
    )?;
    let expected = serde_json::json!([
        {"id":1,"whole":9_007_199_254_740_993_i64,"rounded":0.54},
        {"id":2,"whole":i64::MIN,"rounded":-0.56},
        {"id":3,"whole":i64::MAX,"rounded":0.56}
    ]);
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"precise_inputs","rows":[
            {"id":1,"whole":9_007_199_254_740_993_i64,"rounded":0.545},
            {"id":2,"whole":i64::MIN,"rounded":-0.555},
            {"id":3,"whole":i64::MAX,"rounded":0.555}
        ]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_index","table":"precise_inputs","column":"whole"}),
    )?;
    let scanned: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"precise_inputs"}"#))?;
    assert_eq!(scanned["rows"], expected);
    drop(c);
    let c = start_server_in(data.path());
    let scanned: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"precise_inputs"}"#))?;
    assert_eq!(scanned["rows"], expected);
    let found: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"lookup_by_index","table":"precise_inputs","column":"whole","key":9007199254740993}"#,
    ))?;
    assert_eq!(found["rows"], serde_json::json!([expected[0].clone()]));
    Ok(())
}

/// 校验预装类型幂等与冲突保护
#[test]
fn preinstalled_types_are_idempotent_hidden_and_conflict_safe()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let premature = send(&c, &type_seed_request().to_string());
    assert!(premature.contains("login superuser"), "{premature}");
    send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"original-hash"}"#,
    );
    let accounts = send(&c, r#"{"method":"accounts_list"}"#);
    let request = type_seed_request();
    let seeded: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
    assert_eq!(seeded["status"], "rows", "{seeded}");
    assert_eq!(seeded["rows"].as_array().map(Vec::len), Some(2));
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(&c, &request.to_string()))?,
        seeded
    );
    let mut conflict = request;
    conflict["types"][1]["base_type"] = "int".into();
    let rejected = send(&c, &conflict.to_string());
    assert!(rejected.contains("definition conflict: text"), "{rejected}");
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(&c, &type_seed_request().to_string()))?,
        seeded
    );
    assert_eq!(send(&c, r#"{"method":"accounts_list"}"#), accounts);
    let catalog: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(
        data.path().join("system/catalog.json"),
    )?)?;
    assert_eq!(catalog["tables"]["__system_types"]["system"], true);
    assert_eq!(catalog["tables"]["__system_types"]["row_count"], 2);
    let denied = send(
        &c,
        r#"{"method":"scan","database":"system","table":"__system_types"}"#,
    );
    assert!(denied.contains("reserved system table"), "{denied}");
    Ok(())
}

/// 类型预装失败保留日志并在重启后恢复
#[test]
fn preinstalled_types_recover_after_catalog_write_failure() -> Result<(), Box<dyn std::error::Error>>
{
    let (c, data) = start_server();
    send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash"}"#,
    );
    std::fs::create_dir(data.path().join("system/catalog.json.pending"))?;
    let failed = send(&c, &type_seed_request().to_string());
    assert!(failed.contains("error"), "{failed}");
    assert!(std::fs::metadata(data.path().join("system/wal.log"))?.len() > 0);
    assert!(send(&c, &type_seed_request().to_string()).contains("recovery required"));
    drop(c);
    std::fs::remove_dir(data.path().join("system/catalog.json.pending"))?;
    let c = start_server_in(data.path());
    let restored: serde_json::Value =
        serde_json::from_str(&send(&c, &type_seed_request().to_string()))?;
    assert_eq!(
        restored["rows"].as_array().map(Vec::len),
        Some(2),
        "{restored}"
    );
    Ok(())
}

/// 类型目录不覆盖未登记的现有文件
#[test]
fn preinstalled_types_reject_reserved_file_collision() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash"}"#,
    );
    let path = data.path().join("system/__system_types.db");
    std::fs::write(&path, b"preserved")?;
    let rejected = send(&c, &type_seed_request().to_string());
    assert!(
        rejected.contains("reserved type file collision"),
        "{rejected}"
    );
    assert_eq!(std::fs::read(path)?, b"preserved");
    Ok(())
}

/// 命名类型引用与删除依赖在写入时校验
#[test]
fn domain_dependencies_are_checked_before_wal() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    let columns = serde_json::json!([{"name":"code","ty":"domain(code,int)"}]);
    let missing = serde_json::json!({"method":"create_table","table":"typed","columns":columns});
    let response: serde_json::Value = serde_json::from_str(&send(&c, &missing.to_string()))?;
    assert_eq!(response["status"], "error");
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"__system_domain_code","columns":[{"name":"base","ty":"int"}]}),
    )?;
    let forged = serde_json::json!({"method":"create_table","table":"forged","columns":[{"name":"code","ty":"domain(code,str)"}]});
    let response: serde_json::Value = serde_json::from_str(&send(&c, &forged.to_string()))?;
    assert_eq!(response["status"], "error");
    request_ok(&c, missing)?;
    let response: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"drop_table","table":"__system_domain_code"}"#,
    ))?;
    assert_eq!(response["status"], "error");
    request_ok(
        &c,
        serde_json::json!({"method":"drop_table","table":"typed"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"drop_table","table":"__system_domain_code"}),
    )?;
    let response: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"create_table","table":"stale","columns":[{"name":"code","ty":"domain(code,int)"}]}"#,
    ))?;
    assert_eq!(response["status"], "error");
    Ok(())
}

/// 领域发布复查快照且通过现有日志恢复
#[test]
fn domain_alter_snapshot_conflicts_and_recovers() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"__system_domain_qty","columns":[{"name":"base","ty":"int"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"items","columns":[{"name":"qty","ty":"domain(qty,int)"}]}),
    )?;
    let before: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"domain_snapshot"}"#))?;
    assert_eq!(before["status"], "domain_snapshot");
    assert!(!before.to_string().contains("__system_users"));
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"qty":4}}),
    )?;
    let columns = serde_json::json!([{"name":"base","ty":"int","nullable":false,"default":3},
        {"name":"check_positive","ty":"bool","check":"VALUE > 0"}]);
    let mut alteration = serde_json::json!({"method":"alter_domain","table":"__system_domain_qty","columns":columns,"checkpoint":before["checkpoint"]});
    let stale: serde_json::Value = serde_json::from_str(&send(&c, &alteration.to_string()))?;
    assert!(
        stale["message"]
            .as_str()
            .unwrap()
            .contains("serialization_failure")
    );
    let current: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"domain_snapshot"}"#))?;
    assert_eq!(
        current["rows"]
            .as_array()
            .unwrap()
            .iter()
            .find(|row| row[0] == "items")
            .unwrap()[1],
        serde_json::json!([{"qty":4}])
    );
    alteration["checkpoint"] = current["checkpoint"].clone();
    let durable_paths = ["catalog.json", "wal.log", "wal.checkpoint"]
        .map(|name| data.path().join("databases/main").join(name));
    let durable_before = durable_paths
        .iter()
        .map(std::fs::read)
        .collect::<std::io::Result<Vec<_>>>()?;
    let mut forged = alteration.clone();
    forged["columns"][0]["ty"] = "str".into();
    let rejected: serde_json::Value = serde_json::from_str(&send(&c, &forged.to_string()))?;
    assert!(rejected["message"].as_str().unwrap().contains("base type"));
    let durable_after = durable_paths
        .iter()
        .map(std::fs::read)
        .collect::<std::io::Result<Vec<_>>>()?;
    assert_eq!(durable_before, durable_after);
    request_ok(&c, alteration)?;
    let changed: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"domain_snapshot"}"#))?;
    let definition = changed["schemas"]
        .as_array()
        .unwrap()
        .iter()
        .find(|info| info["table"] == "__system_domain_qty")
        .unwrap();
    assert_eq!(definition["schema_version"], "2");
    assert_eq!(definition["columns"][0]["nullable"], false);
    drop(c);
    // 模拟日志已提交、目录尚未应用的中断。
    let wal = Wal::new(data.path().join("databases/main/wal.log"));
    let recovered_columns =
        serde_json::from_value(serde_json::json!([{"name":"base","ty":"int","default":6},
        {"name":"check_positive","ty":"bool","check":"VALUE > 0"}]))?;
    wal.append_group(&[WalOp::ReplaceSchema {
        switch: None,
        table: "__system_domain_qty".into(),
        columns: recovered_columns,
        rows: vec![],
        schema_version: Some(3),
    }])?;
    let c = start_server_in(data.path());
    let recovered: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"__system_domain_qty"}"#,
    ))?;
    assert_eq!(recovered["schema_version"], "3");
    assert_eq!(recovered["columns"][0]["default"], 6);
    assert_eq!(recovered["columns"][1]["check"], "VALUE > 0");
    drop(c);
    let c = start_server_in(data.path());
    let repeated: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"__system_domain_qty"}"#,
    ))?;
    assert_eq!(repeated, recovered);
    Ok(())
}

/// 嵌套类型依赖与重启持久化
#[test]
fn nested_domains_preserve_dependencies_across_restart() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"__system_domain_root","columns":[{"name":"base","ty":"int"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"__system_domain_child","columns":[{"name":"base","ty":"domain(root,int)"}]}),
    )?;
    let rejected: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"drop_table","table":"__system_domain_root"}"#,
    ))?;
    assert_eq!(rejected["status"], "error");
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"typed","columns":[{"name":"id","ty":"domain(child,domain(root,int))"}]}),
    )?;
    let forged: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"create_table","table":"forged","columns":[{"name":"id","ty":"domain(child,domain(root,str))"}]}"#,
    ))?;
    assert_eq!(forged["status"], "error");
    drop(c);

    let c = start_server_in(data.path());
    let schema: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"describe_table","table":"typed"}"#))?;
    assert_eq!(schema["status"], "schema");
    assert_eq!(schema["columns"][0]["ty"], "domain(child,domain(root,int))");
    request_ok(
        &c,
        serde_json::json!({"method":"drop_table","table":"typed"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"drop_table","table":"__system_domain_child"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"drop_table","table":"__system_domain_root"}),
    )?;
    Ok(())
}
