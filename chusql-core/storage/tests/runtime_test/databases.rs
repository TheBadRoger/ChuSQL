use super::*;

// 库隔离、系统表边界与数据库目录恢复。

/// 跨库并发互不串数据，目录查询不被写饿死
#[test]
fn concurrent_requests_across_databases_stay_isolated() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    let request =
        |c: &Storage, value: serde_json::Value| -> Result<serde_json::Value, serde_json::Error> {
            serde_json::from_str(&send(c, &value.to_string()))
        };
    let databases = ["alpha", "beta"];
    for database in databases {
        assert_eq!(
            request(
                &c,
                serde_json::json!({"method":"create_database","database":database})
            )?["status"],
            "ok"
        );
        assert_eq!(
            request(
                &c,
                serde_json::json!({"method":"create_table","database":database,"table":"items","columns":[{"name":"id","ty":"int"}]})
            )?["status"],
            "ok"
        );
    }

    let storage = Arc::clone(&c);
    let written = 40;
    std::thread::scope(|scope| {
        let writers: Vec<_> = databases
            .iter()
            .map(|database| {
                let storage = Arc::clone(&storage);
                let database = database.to_string();
                scope.spawn(move || {
                    for i in 1..=written {
                        let line = format!(
                            r#"{{"method":"insert","database":"{database}","table":"items","row":{{"id":{i}}}}}"#
                        );
                        let value: serde_json::Value = serde_json::from_str(&storage.request_line(&line)).expect("json");
                        assert_eq!(value["status"], "ok", "{database}: {value}");
                    }
                    database
                })
            })
            .collect();
        let catalog = {
            let storage = Arc::clone(&storage);
            scope.spawn(move || {
                for _ in 0..40 {
                    for line in [
                        r#"{"method":"list_databases"}"#,
                        r#"{"method":"all_catalogs"}"#,
                    ] {
                        let value: serde_json::Value =
                            serde_json::from_str(&storage.request_line(line)).expect("json");
                        assert_ne!(value["status"], "error", "{line}: {value}");
                    }
                }
            })
        };
        for writer in writers {
            writer.join().expect("writer thread");
        }
        catalog.join().expect("catalog thread");
    });

    for database in databases {
        let rows = request(
            &c,
            serde_json::json!({"method":"scan","database":database,"table":"items"}),
        )?["rows"]
            .clone();
        assert_eq!(
            rows.as_array().expect("rows").len(),
            written,
            "{database} 行数不对"
        );
    }
    Ok(())
}

/// 各库字典与行互相隔离，删库不影响别库
#[test]
fn databases_isolate_catalog_and_rows() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let request =
        |c: &Storage, value: serde_json::Value| -> Result<serde_json::Value, serde_json::Error> {
            serde_json::from_str(&send(c, &value.to_string()))
        };
    for database in ["alpha", "beta"] {
        assert_eq!(
            request(
                &c,
                serde_json::json!({"method":"create_database","database":database})
            )?["status"],
            "ok"
        );
        assert_eq!(
            request(
                &c,
                serde_json::json!({"method":"create_table","database":database,"table":"items","columns":[{"name":"id","ty":"int"}]})
            )?["status"],
            "ok"
        );
    }
    assert_eq!(
        request(
            &c,
            serde_json::json!({"method":"insert","database":"alpha","table":"items","row":{"id":1}})
        )?["status"],
        "ok"
    );
    assert_eq!(
        request(
            &c,
            serde_json::json!({"method":"scan","database":"alpha","table":"items"})
        )?["rows"],
        serde_json::json!([{"id":1}])
    );
    assert_eq!(
        request(
            &c,
            serde_json::json!({"method":"scan","database":"beta","table":"items"})
        )?["rows"],
        serde_json::json!([])
    );
    assert_eq!(
        request(&c, serde_json::json!({"method":"list_tables"}))?["tables"],
        serde_json::json!([])
    );
    assert!(data.path().join("databases/main/catalog.json").is_file());
    assert!(data.path().join("databases/alpha/catalog.json").is_file());
    assert!(data.path().join("databases/beta/catalog.json").is_file());
    assert_eq!(
        request(
            &c,
            serde_json::json!({"method":"drop_database","database":"alpha"})
        )?["status"],
        "ok"
    );
    assert_eq!(
        request(
            &c,
            serde_json::json!({"method":"scan","database":"alpha","table":"items"})
        )?["status"],
        "error"
    );
    assert_eq!(
        request(
            &c,
            serde_json::json!({"method":"scan","database":"beta","table":"items"})
        )?["rows"],
        serde_json::json!([])
    );
    Ok(())
}

/// 非法库名被拒；system 是唯一保留库
#[test]
fn databases_reject_unsafe_names_and_keep_only_system_reserved()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    for database in ["", "../escape", "a/b", "a.b", "CON", "__system_users"] {
        let response: serde_json::Value = serde_json::from_str(&send(
            &c,
            &serde_json::json!({"method":"create_database","database":database}).to_string(),
        ))?;
        assert_eq!(response["status"], "error", "{database}: {response}");
    }
    // system 是唯一的保留库：不能建、不能删
    for method in ["create_database", "drop_database"] {
        let response: serde_json::Value = serde_json::from_str(&send(
            &c,
            &serde_json::json!({"method":method,"database":"system"}).to_string(),
        ))?;
        assert_eq!(response["status"], "error", "{method}: {response}");
    }
    // test 不再是保留名：能建、也能删（不再有默认工作库）
    let created: serde_json::Value = serde_json::from_str(&send(
        &c,
        &serde_json::json!({"method":"create_database","database":"test"}).to_string(),
    ))?;
    assert_eq!(created["status"], "ok", "{created}");
    assert!(data.path().join("databases/test/catalog.json").is_file());
    let dropped: serde_json::Value = serde_json::from_str(&send(
        &c,
        &serde_json::json!({"method":"drop_database","database":"test"}).to_string(),
    ))?;
    assert_eq!(dropped["status"], "ok", "{dropped}");
    assert!(!data.path().join("databases/test").exists());
    assert!(data.path().join("system/catalog.json").is_file());
    Ok(())
}

/// 账号只存在 system 库，默认工作库不存在
#[test]
fn system_database_owns_accounts_and_nothing_is_default() -> Result<(), Box<dyn std::error::Error>>
{
    let (c, data) = start_server();
    // 启动只建 system，另一个是测试自己建的 main
    let listed: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"list_databases"}"#))?;
    assert_eq!(listed["tables"], serde_json::json!(["main", "system"]));
    let created: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"account_create","user":"alice","password_hash":"hash-1"}"#,
    ))?;
    assert_eq!(created["status"], "accounts", "{created}");
    assert!(data.path().join("system/__system_users.db").is_file());
    // 账号是全局的：请求里带的库名对账号操作不起作用
    let accounts: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"accounts_list","database":"sales"}"#,
    ))?;
    assert_eq!(accounts["status"], "accounts");
    assert_eq!(accounts["accounts"][0]["user"], "alice");
    // 裸表名落到选中的库（测试补的是 main）
    assert_eq!(
        request_ok(
            &c,
            serde_json::json!({"method":"create_table","table":"items","columns":[{"name":"id","ty":"int"}]})
        )?,
        ()
    );
    assert!(data.path().join("databases/main/items.db").is_file());
    assert!(!data.path().join("items.db").exists());
    assert!(!data.path().join("test").exists());
    Ok(())
}

/// 裸表名没选库会被拒；限定名不用选库
#[test]
fn unqualified_requests_need_a_selected_database() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    let response: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"scan","table":"items"}"#))?;
    assert_eq!(response["status"], "error", "{response}");
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("no database selected"),
        "{response}"
    );
    let created: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"create_table","table":"items","columns":[{"name":"id","ty":"int"}]}"#,
    ))?;
    assert_eq!(created["status"], "ok", "{created}");
    let qualified: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"scan","table":"main.items"}"#))?;
    assert_eq!(qualified["status"], "rows", "{qualified}");
    let unknown: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"scan","table":"ghost.items"}"#))?;
    assert_eq!(unknown["status"], "error", "{unknown}");
    assert!(
        unknown["message"]
            .as_str()
            .unwrap_or("")
            .contains("unknown database"),
        "{unknown}"
    );
    Ok(())
}

/// 命名库重启后仍在，账号仍是全局的
#[test]
fn named_database_survives_restart_and_accounts_stay_global()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    for request in [
        serde_json::json!({"method":"create_database","database":"sales"}),
        serde_json::json!({"method":"create_table","database":"sales","table":"items","columns":[{"name":"id","ty":"int"}]}),
        serde_json::json!({"method":"insert","database":"sales","table":"items","row":{"id":7}}),
    ] {
        let result: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
        assert_eq!(result["status"], "ok");
    }
    drop(c);
    let c = start_server_in(data.path());
    let rows: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"sales.items"}"#))?;
    assert_eq!(rows["rows"], serde_json::json!([{"id":7}]));
    let accounts: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"accounts_list","database":"sales"}"#,
    ))?;
    assert_eq!(accounts["status"], "accounts");
    let hidden: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"scan","table":"sales.__system_users"}"#,
    ))?;
    assert_eq!(hidden["status"], "error");
    Ok(())
}

/// 保留系统表拒绝所有通用操作
#[test]
fn reserved_tables_reject_every_generic_operation() -> std::io::Result<()> {
    let (c, _data) = start_server();
    for method in [
        "scan",
        "insert",
        "insert_batch",
        "delete_keys",
        "lookup_by_index",
        "replace_all",
        "describe_table",
        "create_table",
        "drop_table",
        "create_index",
        "drop_index",
        "drop_column",
    ] {
        let request = serde_json::json!({"method": method, "table": "__system_users",
            "column": "id", "key": 1, "keys": [], "row": {"id": 1}, "rows": [], "columns": []});
        let result = send(&c, &request.to_string());
        assert!(
            result.contains("reserved system table"),
            "{method}: {result}"
        );
    }
    Ok(())
}

/// 通用接口拒绝表名与列名里的路径别名
#[test]
fn generic_ipc_rejects_path_aliases() -> std::io::Result<()> {
    let (c, _data) = start_server();
    for table in ["../__system_users", "__SYSTEM_USERS", "__system_users."] {
        let result = send(
            &c,
            &serde_json::json!({"method":"scan", "table":table}).to_string(),
        );
        assert!(result.contains("error"), "{result}");
    }
    let result = send(
        &c,
        r#"{"method":"create_index","table":"business","column":"../__system_users"}"#,
    );
    assert!(result.contains("invalid column name"), "{result}");
    Ok(())
}

/// 配置文件真的生效
#[test]
fn config_file_is_used() {
    let dir = tempfile::tempdir().unwrap();
    let data_dir = dir.path().join("data");
    let config_path = dir.path().join("chusql-core-storage.toml");

    let text = format!(
        "[storage]\ndata_dir = \"{}\"\n[log]\nlevel = \"debug\"\n",
        data_dir.display().to_string().replace('\\', "/")
    );
    std::fs::write(&config_path, text).unwrap();

    let c = open_storage(&config_path);
    bootstrap(&c);

    assert_eq!(send(&c, r#"{"method":"ping"}"#), r#"{"status":"pong"}"#);
    let r = send(&c, r#"{"method":"insert","table":"cfg","row":{"id":1}}"#);
    assert!(r.contains(r#""status":"ok""#), "insert: {}", r);

    assert!(
        data_dir.join("databases/main/cfg.db").exists(),
        "data dir from config file was not used"
    );
}

/// 重启只清除未发布的候选库和已删除的目录
#[test]
fn interrupted_database_renames_do_not_resurrect_or_reuse_ids()
-> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::catalog::Catalog;
    use serde_json::json;
    let (c, data) = start_server();
    let root = data.path().join("databases");
    request_ok(&c, json!({"method":"create_database","database":"gone"}))?;
    let old = Catalog::load(root.join("gone/catalog.json"))?.database_id;
    drop(c);
    let dropped = root.join(".dropped-gone-1797223775862912307");
    let creating = root.join(".creating-newdb-1797223775862912308");
    let unknown = root.join(".creating-unrelated-files");
    std::fs::rename(root.join("gone"), &dropped)?;
    std::fs::create_dir(&creating)?;
    std::fs::write(creating.join("catalog.json.pending"), b"partial")?;
    std::fs::create_dir(&unknown)?;
    for _ in 0..2 {
        let c = start_server_in(data.path());
        assert!(!dropped.exists() && !creating.exists() && unknown.is_dir());
        let names: serde_json::Value =
            serde_json::from_str(&send_raw(&c, r#"{"method":"list_databases"}"#))?;
        assert_eq!(names["status"], "tables");
        assert!(
            !names["tables"]
                .as_array()
                .unwrap()
                .iter()
                .any(|n| n == "gone" || n == "newdb")
        );
    }
    let c = start_server_in(data.path());
    request_ok(&c, json!({"method":"create_database","database":"gone"}))?;
    assert!(Catalog::load(root.join("gone/catalog.json"))?.database_id > old);
    Ok(())
}
