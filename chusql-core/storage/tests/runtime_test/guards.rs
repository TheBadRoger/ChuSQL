use super::*;

// 检查跨库依赖、读写守卫和事务快照。

/// 读取复查跨库依赖而非只复查扫描表
#[test]
fn bound_reads_recheck_dependencies_in_other_databases() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"source","columns":[]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_database","database":"dependency"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","database":"dependency","table":"related","columns":[]}),
    )?;
    let catalog: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"all_catalogs"}"#))?;
    let bindings: Vec<_> = catalog["schemas"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|entry| entry["table"] == "main.source" || entry["table"] == "dependency.related")
        .map(|entry| {
            let mut binding = entry.clone();
            binding["database_id"] = binding["database_id"].as_u64().unwrap().to_string().into();
            binding["object_id"] = binding["object_id"].as_u64().unwrap().to_string().into();
            binding
        })
        .collect();
    assert_eq!(bindings.len(), 2);
    let request = serde_json::json!({"method":"scan","table":"source","schema_guard":bindings});
    let valid: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
    assert_eq!(valid["status"], "guarded");
    request_ok(
        &c,
        serde_json::json!({"method":"replace_schema","database":"dependency","table":"related","columns":[{"name":"new","ty":"int"}],"rows":[]}),
    )?;
    let invalid: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
    assert_eq!(invalid["status"], "error");
    assert!(
        invalid["message"]
            .as_str()
            .unwrap()
            .contains("bound query schema changed: dependency.related")
    );
    Ok(())
}

/// 每种读取都复查守卫，拒绝旧版本与库管理
#[test]
fn bound_reads_validate_dependencies_and_acknowledge_guards()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"guarded","columns":[{"name":"id","ty":"int"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"guarded","row":{"id":7}}),
    )?;
    let catalog: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"list_catalog"}"#))?;
    let mut binding = catalog["schemas"][0].clone();
    binding["database_id"] = binding["database_id"].as_u64().unwrap().to_string().into();
    binding["object_id"] = binding["object_id"].as_u64().unwrap().to_string().into();
    for mut request in [
        serde_json::json!({"method":"scan","table":"guarded"}),
        serde_json::json!({"method":"scan_shard","table":"guarded","shard":0,"shards":1}),
        serde_json::json!({"method":"lookup_by_index","table":"guarded","column":"id","key":7}),
        serde_json::json!({"method":"range_by_index","table":"guarded","column":"id","lo":null,"hi":null}),
    ] {
        request["schema_guard"] = serde_json::json!([binding]);
        let response: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
        assert_eq!(response["status"], "guarded", "{response}");
        assert!(
            response["response"]["status"] == "rows"
                || response["response"]["status"] == "no_index",
            "{response}"
        );
    }
    request_ok(
        &c,
        serde_json::json!({"method":"replace_schema","table":"guarded","columns":[{"name":"id","ty":"int"},{"name":"extra","ty":"str"}],"rows":[{"id":7,"extra":"x"}]}),
    )?;
    let stale: serde_json::Value = serde_json::from_str(&send(
        &c,
        &serde_json::json!({"method":"scan","table":"guarded","schema_guard":[binding]})
            .to_string(),
    ))?;
    assert_eq!(stale["status"], "error");
    assert!(
        stale["message"]
            .as_str()
            .unwrap()
            .contains("bound query schema changed")
    );
    let write: serde_json::Value = serde_json::from_str(&send(&c, &serde_json::json!({"method":"insert","table":"guarded","row":{"id":9},"schema_guard":[binding]}).to_string()))?;
    assert_eq!(write["status"], "error");
    let management: serde_json::Value = serde_json::from_str(&send_raw(
        &c,
        &serde_json::json!({"method":"create_database","database":"blocked","schema_guard":[]})
            .to_string(),
    ))?;
    assert_eq!(management["status"], "error");
    let databases: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"list_databases"}"#))?;
    assert!(
        !databases["tables"]
            .as_array()
            .unwrap()
            .iter()
            .any(|database| database == "blocked")
    );
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"guarded"}"#))?;
    assert_eq!(rows["rows"].as_array().unwrap().len(), 1);
    Ok(())
}

/// 写入持独占门并拒绝过期或不含目标的守卫
#[test]
fn bound_writes_validate_before_publishing() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"writes","columns":[{"name":"id","ty":"int"}]}),
    )?;
    let catalog: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"list_catalog"}"#))?;
    let mut binding = catalog["schemas"][0].clone();
    binding["database_id"] = binding["database_id"].as_u64().unwrap().to_string().into();
    binding["object_id"] = binding["object_id"].as_u64().unwrap().to_string().into();
    let ready: serde_json::Value = serde_json::from_str(&send(
        &c,
        &serde_json::json!({"method":"validate_write","table":"writes","schema_guard":[binding]})
            .to_string(),
    ))?;
    assert_eq!(ready["status"], "guarded");
    assert_eq!(ready["response"]["status"], "ok");
    let unguarded: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"validate_write","table":"writes"}"#))?;
    assert_eq!(unguarded["status"], "error");
    for mut request in [
        serde_json::json!({"method":"insert","table":"writes","row":{"id":1}}),
        serde_json::json!({"method":"insert_batch","table":"writes","rows":[{"id":2}]}),
        serde_json::json!({"method":"replace_all","table":"writes","rows":[{"id":3}]}),
        serde_json::json!({"method":"delete_keys","table":"writes","keys":[3]}),
    ] {
        request["schema_guard"] = serde_json::json!([binding]);
        let response: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
        assert_eq!(response["status"], "guarded", "{response}");
        assert_eq!(response["response"]["status"], "ok", "{response}");
    }
    let missing: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"insert","table":"writes","row":{"id":9},"schema_guard":[]}"#,
    ))?;
    assert_eq!(missing["status"], "error");
    request_ok(
        &c,
        serde_json::json!({"method":"drop_table","table":"writes"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"writes","columns":[{"name":"id","ty":"int"}]}),
    )?;
    let stale: serde_json::Value = serde_json::from_str(&send(&c, &serde_json::json!({"method":"insert","table":"writes","row":{"id":9},"schema_guard":[binding]}).to_string()))?;
    assert_eq!(stale["status"], "error");
    assert!(
        stale["message"]
            .as_str()
            .unwrap()
            .contains("bound query object changed")
    );
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"writes"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([]));
    Ok(())
}

/// 互相依赖的跨库写入按统一顺序取门
#[test]
fn guarded_cross_database_writes_do_not_deadlock() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    for database in ["guard_a", "guard_b"] {
        request_ok(
            &c,
            serde_json::json!({"method":"create_database","database":database}),
        )?;
        request_ok(
            &c,
            serde_json::json!({"method":"create_table","database":database,"table":"items","columns":[{"name":"id","ty":"int"}]}),
        )?;
    }
    let catalog: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"all_catalogs"}"#))?;
    let bindings: Vec<_> = catalog["schemas"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|entry| entry["table"] == "guard_a.items" || entry["table"] == "guard_b.items")
        .map(|entry| {
            let mut binding = entry.clone();
            binding["database_id"] = binding["database_id"].as_u64().unwrap().to_string().into();
            binding["object_id"] = binding["object_id"].as_u64().unwrap().to_string().into();
            binding
        })
        .collect();
    assert_eq!(bindings.len(), 2);
    let barrier = Arc::new(std::sync::Barrier::new(2));
    let (sender, receiver) = std::sync::mpsc::channel();
    let workers: Vec<_> = ["guard_a", "guard_b"].into_iter().map(|database| {
        let storage = Arc::clone(&c);
        let barrier = Arc::clone(&barrier);
        let sender = sender.clone();
        let bindings = bindings.clone();
        std::thread::spawn(move || {
            for id in 0..16 {
                barrier.wait();
                let response = storage.request_line(&serde_json::json!({
                    "method":"insert","database":database,"table":"items","row":{"id":id},"schema_guard":bindings
                }).to_string());
                sender.send(response).unwrap();
            }
        })
    }).collect();
    drop(sender);
    for _ in 0..32 {
        let response: serde_json::Value =
            serde_json::from_str(&receiver.recv_timeout(std::time::Duration::from_secs(10))?)?;
        assert_eq!(response["status"], "guarded", "{response}");
        assert_eq!(response["response"]["status"], "ok", "{response}");
    }
    for worker in workers {
        worker.join().unwrap();
    }
    for database in ["guard_a", "guard_b"] {
        let rows: serde_json::Value = serde_json::from_str(&send_raw(
            &c,
            &serde_json::json!({"method":"scan","database":database,"table":"items"}).to_string(),
        ))?;
        assert_eq!(rows["rows"].as_array().unwrap().len(), 16);
    }
    Ok(())
}

/// 限定快照不暴露无关表，只读结束拒绝未提交写入
#[test]
fn scoped_read_checks_sources_and_refuses_staged_writes() -> Result<(), Box<dyn std::error::Error>>
{
    use serde_json::json;
    let (c, _data) = start_server();
    for table in ["items", "unrelated"] {
        request_ok(
            &c,
            json!({"method":"create_table","table":table,"columns":[{"name":"id","ty":"int"}]}),
        )?;
    }
    let snapshot: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"mvcc_begin","tables":[],"sources":["items","items","__system_users"]}"#,
    ))?;
    assert_eq!(snapshot["rows"], json!([["items", []]]));
    assert_eq!(snapshot["schemas"].as_array().unwrap().len(), 1);
    let token = &snapshot["transaction"];
    let outside = json!({"method":"mvcc_read","transaction":token,"tables":["unrelated"]});
    assert!(send(&c, &outside.to_string()).contains("unknown transaction read table"));
    let finish = json!({"method":"mvcc_finish_read","transaction":token});
    request_ok(&c, finish.clone())?;
    assert!(send(&c, &finish.to_string()).contains("transaction no longer exists"));
    let writer: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"mvcc_begin","tables":[]}"#))?;
    let token = &writer["transaction"];
    request_ok(
        &c,
        json!({"method":"mvcc_lock","transaction":token,"ops":[{"op":"upsert","table":"items","rows":[{"id":1}]}]}),
    )?;
    let finish = json!({"method":"mvcc_finish_read","transaction":token});
    assert!(send(&c, &finish.to_string()).contains("rejected transaction with writes"));
    request_ok(&c, json!({"method":"mvcc_rollback","transaction":token}))?;
    request_ok(
        &c,
        json!({"method":"insert","table":"items","row":{"id":1}}),
    )?;
    Ok(())
}

/// 快照令牌复用须复查库身份和最新提交点
#[test]
fn versioned_database_snapshots_change_only_after_publication()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let snapshot: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"database_snapshot"}"#))?;
    assert_eq!(snapshot["status"], "domain_snapshot");
    let token = snapshot["checkpoint"].as_str().unwrap();
    let same: serde_json::Value = serde_json::from_str(&send(
        &c,
        &serde_json::json!({"method":"database_snapshot","checkpoint":token}).to_string(),
    ))?;
    assert_eq!(same["status"], "snapshot_unchanged");
    assert!(same.get("rows").is_none());
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"items","row":{"id":1,"value":"v1"}}),
    )?;
    let changed: serde_json::Value = serde_json::from_str(&send(
        &c,
        &serde_json::json!({"method":"database_snapshot","checkpoint":token}).to_string(),
    ))?;
    assert_eq!(changed["status"], "domain_snapshot");
    assert_ne!(changed["checkpoint"], snapshot["checkpoint"]);
    assert!(
        changed["rows"]
            .as_array()
            .unwrap()
            .iter()
            .any(|table| table[0] == "items"
                && table[1] == serde_json::json!([{"id":1,"value":"v1"}]))
    );
    drop(c);
    let c = start_server_in(data.path());
    let same: serde_json::Value = serde_json::from_str(&send(
        &c,
        &serde_json::json!({"method":"database_snapshot","checkpoint":changed["checkpoint"]})
            .to_string(),
    ))?;
    assert_eq!(same["status"], "snapshot_unchanged");
    let page_versions: serde_json::Value = serde_json::from_slice(&std::fs::read(
        data.path().join("databases/main/items.db.pages"),
    )?)?;
    assert!(page_versions["pages"]["0"].as_u64().unwrap() > 0);
    Ok(())
}
