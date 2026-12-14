use super::*;

// 对象编号、结构变更和目录升级。

/// 对象编号区分跨库同名及删除重建
#[test]
fn object_identity_tracks_database_and_table_incarnations() -> Result<(), Box<dyn std::error::Error>>
{
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_database","database":"other"}),
    )?;
    for database in ["main", "other"] {
        request_ok(
            &c,
            serde_json::json!({"method":"create_table","database":database,"table":"items","columns":[{"name":"id","ty":"int"}]}),
        )?;
    }
    let old: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"resolve_object","database":"main","table":"items"}"#,
    ))?;
    let other: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"resolve_object","database":"other","table":"items"}"#,
    ))?;
    assert_eq!(old["status"], "object");
    assert_ne!(old["database_id"], other["database_id"]);
    assert!(old["object_id"].as_u64().unwrap() > 0);
    let catalog: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"list_catalog","database":"main"}"#))?;
    let info = catalog["schemas"]
        .as_array()
        .unwrap()
        .iter()
        .find(|entry| entry["table"] == "items")
        .unwrap();
    assert_eq!(info["database_id"], old["database_id"]);
    assert_eq!(info["object_id"], old["object_id"]);
    drop(c);
    let c = start_server_in(data.path());
    let stable: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"resolve_object","database":"main","table":"items"}"#,
    ))?;
    assert_eq!(stable, old);
    request_ok(
        &c,
        serde_json::json!({"method":"drop_table","database":"main","table":"items"}),
    )?;
    assert!(
        send(
            &c,
            r#"{"method":"resolve_object","database":"main","table":"items"}"#
        )
        .contains("unknown table")
    );
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","database":"main","table":"items","columns":[{"name":"id","ty":"int"}]}),
    )?;
    let new: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"resolve_object","database":"main","table":"items"}"#,
    ))?;
    assert_eq!(new["database_id"], old["database_id"]);
    assert_ne!(new["object_id"], old["object_id"]);
    request_ok(
        &c,
        serde_json::json!({"method":"drop_database","database":"other"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_database","database":"other"}),
    )?;
    let new_database: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"resolve_object","database":"other"}"#,
    ))?;
    assert_ne!(new_database["database_id"], other["database_id"]);
    assert!(new_database["object_id"].is_null());
    drop(c);
    Ok(())
}

/// 建表应用失败后按日志恢复原编号
#[test]
fn object_id_survives_committed_create_recovery() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    let directory = data.path().join("databases/main");
    let pending = directory.join("catalog.json.pending");
    std::fs::create_dir(&pending)?;
    assert!(
        send(
            &c,
            r#"{"method":"create_table","table":"recovered","columns":[{"name":"id","ty":"int"}]}"#
        )
        .contains("error")
    );
    assert!(
        send(
            &c,
            r#"{"method":"resolve_object","database":"main","table":"recovered"}"#
        )
        .contains("recovery required")
    );
    let wal = Wal::new(directory.join("wal.log"));
    let scan = wal.read_all()?;
    let id = scan
        .records
        .iter()
        .find_map(|(_, op)| match op {
            WalOp::CreateTable {
                table, object_id, ..
            } if table == "recovered" => *object_id,
            _ => None,
        })
        .unwrap();
    drop(wal);
    drop(c);
    std::fs::remove_dir(pending)?;
    let c = start_server_in(data.path());
    let resolved: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"resolve_object","database":"main","table":"recovered"}"#,
    ))?;
    assert_eq!(resolved["object_id"], id);
    Ok(())
}

/// 描述与目录均透传精确版本字符串
#[test]
fn catalog_schema_versions_are_exact_and_validated() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::protocol::TableSchemaWire;
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"versioned","columns":[{"name":"id","ty":"int"}]}),
    )?;
    let describe: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"versioned"}"#,
    ))?;
    assert_eq!(describe["schema_version"], "1");
    let catalog: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"list_catalog"}"#))?;
    assert_eq!(catalog["schemas"][0]["schema_version"], "1");
    let wire: TableSchemaWire = serde_json::from_value(
        serde_json::json!({"table":"t","columns":[],"schema_version":u64::MAX.to_string()}),
    )?;
    assert_eq!(wire.schema_version, u64::MAX);
    assert_eq!(
        serde_json::to_value(wire)?["schema_version"],
        u64::MAX.to_string()
    );
    for version in [
        serde_json::json!(-1),
        serde_json::json!(1.5),
        serde_json::json!("18446744073709551616"),
        serde_json::json!("+1"),
    ] {
        assert!(
            serde_json::from_value::<TableSchemaWire>(
                serde_json::json!({"table":"t","columns":[],"schema_version":version})
            )
            .is_err()
        );
    }
    Ok(())
}

/// 检查点失败及反复恢复保留结构版本
#[test]
fn schema_versions_survive_checkpoint_failure_and_repeated_recovery()
-> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::catalog::Catalog;
    use chusql_core_storage::wal::{Wal, WalOp};
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"versioned","columns":[{"name":"id","ty":"int"}]}),
    )?;
    let directory = data.path().join("databases/main");
    let pending = directory.join("wal.checkpoint.pending");
    std::fs::create_dir(&pending)?;
    let response = send(
        &c,
        r#"{"method":"replace_schema","table":"versioned","columns":[{"name":"id","ty":"int"},{"name":"tag","ty":"str"}],"rows":[]}"#,
    );
    assert!(response.contains("error"), "{response}");
    let catalog = Catalog::load(directory.join("catalog.json"))?;
    let version = catalog.describe("versioned").unwrap().schema_version;
    assert_eq!(version, 2);
    let wal = Wal::new(directory.join("wal.log"));
    let records = wal.read_all()?.records;
    assert!(records.iter().any(|(_, op)| matches!(
        op,
        WalOp::ReplaceSchema {
            schema_version: Some(2),
            ..
        }
    )));
    let columns = catalog.describe("versioned").unwrap().columns.clone();
    drop(wal);
    drop(c);
    std::fs::remove_dir(pending)?;
    for _ in 0..2 {
        let wal = Wal::new(directory.join("wal.log"));
        wal.append_group(&[
            WalOp::ReplaceSchema {
                switch: None,
                table: "versioned".into(),
                columns: vec![],
                rows: vec![],
                schema_version: Some(1),
            },
            WalOp::ReplaceSchema {
                switch: None,
                table: "versioned".into(),
                columns: columns.clone(),
                rows: vec![],
                schema_version: Some(version),
            },
        ])?;
        drop(wal);
        let c = start_server_in(data.path());
        let catalog = Catalog::load(directory.join("catalog.json"))?;
        assert_eq!(
            catalog.describe("versioned").unwrap().schema_version,
            version
        );
        assert_eq!(catalog.describe("versioned").unwrap().columns, columns);
        assert_eq!(std::fs::metadata(directory.join("wal.log"))?.len(), 0);
        drop(c);
    }
    Ok(())
}

/// 并发建表分配互不重复的编号
#[test]
fn concurrent_table_creation_allocates_distinct_object_ids()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    let workers: Vec<_> = (0..16)
        .map(|index| {
            let storage = Arc::clone(&c);
            std::thread::spawn(move || {
                storage.request_line(&serde_json::json!({
            "method":"create_table", "database":"main", "table":format!("concurrent_{index}"),
            "columns":[{"name":"id","ty":"int"}]
        }).to_string())
            })
        })
        .collect();
    for worker in workers {
        let result: serde_json::Value = serde_json::from_str(&worker.join().unwrap())?;
        assert_eq!(result["status"], "ok");
    }
    let response: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"list_catalog","database":"main"}"#))?;
    let ids: std::collections::HashSet<_> = response["schemas"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|schema| schema["table"].as_str().unwrap().starts_with("concurrent_"))
        .map(|schema| schema["object_id"].as_u64().unwrap())
        .collect();
    assert_eq!(ids.len(), 16);
    assert!(!ids.contains(&0));
    Ok(())
}

/// 只有字典登记的表才算存在，孤儿文件不算
#[test]
fn catalog_is_the_only_table_authority() -> std::io::Result<()> {
    let (c, data) = start_server();
    std::fs::write(data.path().join("databases/main/orphan.db"), b"orphan")?;
    for method in ["scan", "describe_table"] {
        let result = send(&c, &format!(r#"{{"method":"{method}","table":"orphan"}}"#));
        assert!(result.contains("unknown table"), "{result}");
    }
    let result = send(&c, r#"{"method":"list_tables"}"#);
    assert!(!result.contains("orphan"), "{result}");
    Ok(())
}

/// 直接删表后文件不留，重建同名表是空表
#[test]
fn drop_table_removes_files() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"m4_gone","columns":[{"name":"id","ty":"int"},{"name":"note","ty":"text"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_index","table":"m4_gone","column":"note"}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"m4_gone","row":{"id":1,"note":"a"}}),
    )?;
    assert!(
        data.path().join("databases/main/m4_gone.db").exists(),
        "建表要落数据文件"
    );

    request_ok(
        &c,
        serde_json::json!({"method":"drop_table","table":"m4_gone"}),
    )?;
    assert!(
        !data.path().join("databases/main/m4_gone.db").exists(),
        "数据文件要删掉"
    );
    assert!(
        !data.path().join("databases/main/m4_gone.idx").exists(),
        "id 索引要删掉"
    );
    assert!(
        !data.path().join("databases/main/m4_gone.note.idx").exists(),
        "二级索引要删掉"
    );

    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"m4_gone","columns":[{"name":"id","ty":"int"},{"name":"note","ty":"text"}]}),
    )?;
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"m4_gone"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([]), "旧数据不能复活");
    Ok(())
}

/// 重复建表报错且原表仍可扫描
#[test]
fn duplicate_create_preserves_empty_table() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    let create = serde_json::json!({"method":"create_table","table":"dup","columns":[{"name":"id","ty":"int"}]});
    request_ok(&c, create.clone())?;
    let error: serde_json::Value = serde_json::from_str(&send(&c, &create.to_string()))?;
    assert_eq!(error["status"], "error");
    assert!(
        error["message"]
            .as_str()
            .unwrap()
            .contains("already exists")
    );
    let result: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"dup"}"#))?;
    assert_eq!(result["status"], "rows");
    assert_eq!(result["rows"], serde_json::json!([]));
    Ok(())
}

/// 结构校验后有新写入时拒绝提交旧快照
#[test]
fn schema_snapshot_rejects_intervening_writes() -> Result<(), Box<dyn std::error::Error>> {
    use serde_json::json;
    let (c, _data) = start_server();
    request_ok(
        &c,
        json!({"method":"insert","table":"items","row":{"id":1}}),
    )?;
    let snapshot: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"schema_snapshot","table":"items"}"#))?;
    assert_eq!(snapshot["rows"], json!([{"id":1}]));
    request_ok(
        &c,
        json!({"method":"insert","table":"items","row":{"id":2}}),
    )?;
    let replace = json!({"method":"replace_schema","table":"items","checkpoint":snapshot["checkpoint"],
        "columns":[{"name":"key","ty":"int"}],"rows":[{"key":1}]});
    let response = send(&c, &replace.to_string());
    assert!(response.contains("serialization_failure"), "{response}");
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(rows["rows"], json!([{"id":1},{"id":2}]));
    Ok(())
}

/// 提交日志后目录落盘失败，重启时一次切换列和行
#[test]
fn schema_switch_preserves_old_files_until_recovery() -> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::catalog::Catalog;
    use serde_json::json;
    let (c, data) = start_server();
    request_ok(
        &c,
        json!({"method":"insert","table":"items","row":{"id":1,"name":"old"}}),
    )?;
    let dir = data.path().join("databases/main");
    let catalog = dir.join("catalog.json");
    let old = Catalog::load(&catalog)?.describe("items").unwrap().clone();
    let heap = std::fs::read(dir.join("items.db"))?;
    let pending = dir.join("catalog.json.pending");
    std::fs::create_dir(&pending)?;
    let replace = json!({"method":"replace_schema","table":"items",
        "columns":[{"name":"id","ty":"int"},{"name":"label","ty":"str"}],
        "rows":[{"id":1,"label":"old"}]});
    let failed = send(&c, &replace.to_string());
    assert!(failed.contains("error"), "{failed}");
    assert_eq!(std::fs::read(dir.join("items.db"))?, heap);
    assert_eq!(
        Catalog::load(&catalog)?.describe("items").unwrap().columns,
        old.columns
    );
    drop(c);
    std::fs::remove_dir(pending)?;
    for _ in 0..2 {
        let c = start_server_in(data.path());
        let saved = Catalog::load(&catalog)?;
        let current = saved.describe("items").unwrap();
        assert_eq!(current.object_id, old.object_id);
        assert_eq!(current.schema_version, old.schema_version + 1);
        assert!(!current.file_generation.is_empty());
        assert!(!dir.join("items.db").exists());
        let rows: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"scan","table":"items"}"#))?;
        assert_eq!(rows["rows"], replace["rows"]);
    }
    Ok(())
}

/// 约束元数据落盘；replace_schema 换列与行
#[test]
fn replace_schema_rewrites_columns_and_rows() {
    let (c, _data) = start_server();

    let created = send(
        &c,
        r#"{"method":"create_table","table":"alt_t","columns":[{"name":"id","ty":"int","nullable":false,"auto_increment":true,"primary_key":true},{"name":"name","ty":"varchar(8)","default":"x"}]}"#,
    );
    assert!(created.contains(r#""status":"ok""#), "create: {}", created);

    let r = send(
        &c,
        r#"{"method":"insert","table":"alt_t","row":{"id":1,"name":null}}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "insert null: {}", r);
    let r = send(
        &c,
        r#"{"method":"insert","table":"alt_t","row":{"id":2,"name":"b"}}"#,
    );
    assert!(r.contains(r#""status":"ok""#), "insert: {}", r);

    let r = send(&c, r#"{"method":"describe_table","table":"alt_t"}"#);
    assert!(
        r.contains(r#""ty":"varchar(8)""#),
        "type parameters survive: {}",
        r
    );
    assert!(
        r.contains(r#""nullable":false"#),
        "nullability survives: {}",
        r
    );
    assert!(
        r.contains(r#""auto_increment":true"#),
        "auto increment survives: {}",
        r
    );
    assert!(
        r.contains(r#""primary_key":true"#),
        "primary key survives: {}",
        r
    );
    assert!(r.contains(r#""default":"x""#), "default survives: {}", r);
    let scanned = send(&c, r#"{"method":"scan","table":"alt_t"}"#);
    assert!(
        scanned.contains(r#""name":null"#),
        "null value survives a scan: {}",
        scanned
    );

    let replaced = send(
        &c,
        r#"{"method":"replace_schema","table":"alt_t","columns":[{"name":"id","ty":"int","nullable":false},{"name":"tag","ty":"str","nullable":false,"default":"n"}],"rows":[{"id":1,"tag":"a"},{"id":2,"tag":"b"}]}"#,
    );
    assert!(
        replaced.contains(r#""status":"ok""#),
        "replace_schema: {}",
        replaced
    );

    let r = send(&c, r#"{"method":"describe_table","table":"alt_t"}"#);
    assert!(r.contains(r#""name":"tag""#), "new column: {}", r);
    assert!(!r.contains(r#""name":"name""#), "old column gone: {}", r);
    assert!(r.contains(r#""row_count":2"#), "row count rebuilt: {}", r);

    let r = send(&c, r#"{"method":"scan","table":"alt_t"}"#);
    assert!(r.contains(r#""tag":"a""#), "rewritten rows: {}", r);
}

/// 启动时升级旧类型字典，缺的格补 null
#[test]
fn legacy_catalog_and_partial_rows_are_migrated() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"legacy_t","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"},{"name":"age","ty":"int"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","table":"legacy_t","row":{"id":1,"name":"a"}}),
    )?;
    drop(c);

    // 把字典改回老样子：只留 name / ty，类型名写成别名
    let catalog_path = data.path().join("databases/main/catalog.json");
    let mut catalog: serde_json::Value =
        serde_json::from_str(&std::fs::read_to_string(&catalog_path)?)?;
    let columns = catalog["tables"]["legacy_t"]["columns"]
        .as_array_mut()
        .ok_or("missing columns")?;
    for column in columns.iter_mut() {
        let name = column["name"].clone();
        let ty = if column["ty"] == "int" {
            "integer"
        } else {
            "text"
        };
        *column = serde_json::json!({"name": name, "ty": ty});
    }
    std::fs::write(&catalog_path, serde_json::to_string_pretty(&catalog)?)?;

    let c = start_server_in(data.path());

    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"legacy_t"}"#))?;
    assert_eq!(
        rows["rows"],
        serde_json::json!([{"id":1,"name":"a","age":null}]),
        "缺的格要补 null"
    );

    let described: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","table":"legacy_t"}"#,
    ))?;
    let types: Vec<&str> = described["columns"]
        .as_array()
        .ok_or("missing columns")?
        .iter()
        .map(|col| col["ty"].as_str().unwrap_or(""))
        .collect();
    assert_eq!(types, vec!["int", "str", "int"], "老类型名要并到新写法");
    assert!(
        described["columns"][0]["nullable"].is_boolean(),
        "新字段要落盘"
    );

    let saved: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&catalog_path)?)?;
    assert_eq!(saved["tables"]["legacy_t"]["columns"][0]["ty"], "int");
    Ok(())
}
