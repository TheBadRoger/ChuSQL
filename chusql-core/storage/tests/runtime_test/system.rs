use super::*;

// 系统目录、权限快照与离线修复。

/// 检查点损坏不冒充零 LSN且可恢复读取
#[test]
fn system_status_reports_checkpoint_read_errors() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let checkpoint = data.path().join("system/wal.checkpoint");
    let initial: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"system_status"}"#))?;
    assert!(initial["last_lsn"].as_u64().unwrap() > 0);
    request_ok(
        &c,
        serde_json::json!({"method":"object_acl_replace","expected":null,"payload":"{}"}),
    )?;
    let original = std::fs::read(&checkpoint)?;
    let before: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"system_status"}"#))?;
    assert_eq!(before["status"], "system");
    assert!(before["last_lsn"].as_u64().unwrap() > 0);
    std::fs::write(&checkpoint, b"bad")?;
    let broken: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"system_status"}"#))?;
    assert_eq!(broken["status"], "error");
    assert!(
        broken["message"]
            .as_str()
            .unwrap()
            .contains("invalid WAL checkpoint length")
    );
    assert!(broken.get("last_lsn").is_none());
    assert!(send_raw(&c, r#"{"method":"ping"}"#).contains("pong"));
    std::fs::write(&checkpoint, &original)?;
    let restored: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"system_status"}"#))?;
    assert_eq!(restored, before);
    std::fs::remove_file(&checkpoint)?;
    std::fs::create_dir(&checkpoint)?;
    let unreadable: serde_json::Value =
        serde_json::from_str(&send_raw(&c, r#"{"method":"system_status"}"#))?;
    assert_eq!(unreadable["status"], "error");
    assert!(unreadable.get("last_lsn").is_none());
    std::fs::remove_dir(&checkpoint)?;
    std::fs::write(&checkpoint, original)?;
    Ok(())
}

/// 权限快照支持跨页文本并拒绝旧版本覆盖
#[test]
fn object_acl_snapshots_are_private_and_compare_versions() -> Result<(), Box<dyn std::error::Error>>
{
    let (c, data) = start_server();
    let payload = serde_json::json!({"grants": "权限\"\\".repeat(4000)}).to_string();
    request_ok(
        &c,
        serde_json::json!({"method":"object_acl_replace","expected":null,"payload":payload}),
    )?;
    let current: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"object_acl_read"}"#))?;
    assert_eq!(current["rows"][0]["payload"], payload);
    let conflict = send(
        &c,
        r#"{"method":"object_acl_replace","expected":null,"payload":"{}"}"#,
    );
    assert!(conflict.contains("changed concurrently"), "{conflict}");
    assert!(
        send(
            &c,
            r#"{"method":"scan","database":"system","table":"__system_object_acl"}"#
        )
        .contains("reserved system table")
    );
    assert!(!send(&c, r#"{"method":"all_catalogs"}"#).contains("__system_object_acl"));
    drop(c);
    let c = start_server_in(data.path());
    let reloaded: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"object_acl_read"}"#))?;
    assert_eq!(reloaded, current);
    Ok(())
}

/// 权限并发替换只能有一个版本提交
#[test]
fn concurrent_object_acl_replacement_preserves_one_winner() -> Result<(), Box<dyn std::error::Error>>
{
    let (c, _data) = start_server();
    let workers: Vec<_> = (0..8).map(|index| {
        let storage = Arc::clone(&c);
        std::thread::spawn(move || storage.request_line(&serde_json::json!({
            "method":"object_acl_replace","expected":null,"payload":serde_json::json!({"winner":index}).to_string()
        }).to_string()))
    }).collect();
    let replies: Vec<serde_json::Value> = workers
        .into_iter()
        .map(|worker| serde_json::from_str(&worker.join().unwrap()).unwrap())
        .collect();
    assert_eq!(
        replies
            .iter()
            .filter(|reply| reply["status"] == "ok")
            .count(),
        1
    );
    assert_eq!(
        replies
            .iter()
            .filter(|reply| reply["message"]
                .as_str()
                .is_some_and(|message| message.contains("changed concurrently")))
            .count(),
        7
    );
    let loaded: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"object_acl_read"}"#))?;
    assert!(
        serde_json::from_str::<serde_json::Value>(loaded["rows"][0]["payload"].as_str().unwrap())?
            ["winner"]
            .is_number()
    );
    Ok(())
}

/// 权限快照落盘失败后重放完整替换
#[test]
fn object_acl_commit_failure_replays_the_complete_snapshot()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let pending = data.path().join("system/catalog.json.pending");
    std::fs::create_dir(&pending)?;
    let failed = send(
        &c,
        r#"{"method":"object_acl_replace","expected":null,"payload":"{\"version\":1}"}"#,
    );
    assert!(failed.contains("error"), "{failed}");
    assert!(send(&c, r#"{"method":"object_acl_read"}"#).contains("recovery required"));
    drop(c);
    std::fs::remove_dir(pending)?;
    let c = start_server_in(data.path());
    let loaded: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"object_acl_read"}"#))?;
    assert_eq!(loaded["rows"][0]["payload"], "{\"version\":1}");
    Ok(())
}

/// 重置与结构修复保留业务文件及系统数据
#[test]
fn offline_maintenance_preserves_data_and_rejects_live_storage()
-> Result<(), Box<dyn std::error::Error>> {
    let data = tempfile::tempdir()?;
    let config = write_config(data.path());
    let business = data.path().join("databases/business");
    std::fs::create_dir_all(&business)?;
    std::fs::write(business.join("sentinel"), b"business data")?;
    let types = type_seed_request()["types"].clone();
    let request = serde_json::json!({"mode":"reset","user":"root","password_hash":"original-hash","types":types});
    Storage::maintenance(config.to_str(), &request.to_string())?;
    let system = data.path().join("system");
    let credentials = std::fs::read(system.join("__system_users.db"))?;
    let mut catalog: serde_json::Value =
        serde_json::from_slice(&std::fs::read(system.join("catalog.json"))?)?;
    catalog["tables"]["__system_identities"]["columns"] = serde_json::json!([]);
    std::fs::write(system.join("catalog.json"), serde_json::to_vec(&catalog)?)?;
    let repair = serde_json::json!({"mode":"repair","types":types});
    Storage::maintenance(config.to_str(), &repair.to_string())?;
    assert_eq!(
        std::fs::read(system.join("__system_users.db"))?,
        credentials
    );
    assert_eq!(std::fs::read(business.join("sentinel"))?, b"business data");
    let opened = Storage::open(config.to_str())?;
    assert!(
        Storage::maintenance(config.to_str(), &request.to_string())
            .unwrap_err()
            .contains("data directory is in use")
    );
    drop(opened);
    std::fs::remove_file(system.join("__system_users.db"))?;
    let before = std::fs::read(system.join("catalog.json"))?;
    let failure = Storage::maintenance(config.to_str(), &repair.to_string()).unwrap_err();
    assert!(failure.contains("repair would require"));
    assert_eq!(std::fs::read(system.join("catalog.json"))?, before);
    assert!(!system.join("__system_users.db").exists());
    Ok(())
}

/// 缺少可信的编号备份时拒绝重建并保留原始文件
#[test]
fn offline_recovery_requires_trusted_counters() -> Result<(), Box<dyn std::error::Error>> {
    use serde_json::json;
    let data = tempfile::tempdir()?;
    let config = write_config(data.path());
    let types = type_seed_request()["types"].clone();
    let seed = json!({"mode":"reset","user":"root","password_hash":"hash","types":types});
    Storage::maintenance(config.to_str(), &seed.to_string())?;
    let system = data.path().join("system");
    let path = system.join("catalog.json");
    let mut catalog: serde_json::Value = serde_json::from_slice(&std::fs::read(&path)?)?;
    catalog
        .as_object_mut()
        .unwrap()
        .remove("identity_high_water");
    let broken = serde_json::to_vec(&catalog)?;
    std::fs::write(&path, &broken)?;
    std::fs::remove_file(system.join("catalog.recovery"))?;
    let credentials = std::fs::read(system.join("__system_users.db"))?;
    let recover = json!({"mode":"recover","types":types});
    let error = Storage::maintenance(config.to_str(), &recover.to_string()).unwrap_err();
    assert!(error.contains("trusted catalog backup"), "{error}");
    assert_eq!(std::fs::read(path)?, broken);
    assert_eq!(
        std::fs::read(system.join("__system_users.db"))?,
        credentials
    );
    assert!(!data.path().join(".system-publish").exists());
    Ok(())
}

/// 从账号 WAL 恢复缺失凭据文件
#[test]
fn offline_recovery_replays_account_wal() -> Result<(), Box<dyn std::error::Error>> {
    let data = tempfile::tempdir()?;
    let config = write_config(data.path());
    let types = type_seed_request()["types"].clone();
    Storage::maintenance(config.to_str(), &serde_json::json!({"mode":"reset","user":"root","password_hash":"original-hash","types":types}).to_string())?;
    let storage = Storage::open(config.to_str())?;
    let accounts: serde_json::Value =
        serde_json::from_str(&storage.request_line(r#"{"method":"accounts_list"}"#))?;
    let saved = serde_json::from_value(accounts["accounts"].clone())?;
    drop(storage);
    let system = data.path().join("system");
    let wal = chusql_core_storage::wal::Wal::new(system.join("wal.log"));
    wal.append(&chusql_core_storage::wal::WalOp::Accounts {
        accounts: saved,
        removed: Vec::new(),
        migrate_roles: false,
    })?;
    wal.append(&chusql_core_storage::wal::WalOp::Commit)?;
    drop(wal);
    std::fs::remove_file(system.join("__system_users.db"))?;
    Storage::maintenance(
        config.to_str(),
        &serde_json::json!({"mode":"recover","types":types}).to_string(),
    )?;
    let storage = Storage::open(config.to_str())?;
    let restored: serde_json::Value =
        serde_json::from_str(&storage.request_line(r#"{"method":"accounts_list"}"#))?;
    assert_eq!(restored["accounts"], accounts["accounts"]);
    drop(storage);
    std::fs::write(system.join("catalog.json"), b"corrupted catalog")?;
    Storage::maintenance(
        config.to_str(),
        &serde_json::json!({"mode":"recover","types":types}).to_string(),
    )?;
    let storage = Storage::open(config.to_str())?;
    let reconstructed: serde_json::Value =
        serde_json::from_str(&storage.request_line(r#"{"method":"accounts_list"}"#))?;
    assert_eq!(reconstructed["accounts"], accounts["accounts"]);
    Ok(())
}

/// 老系统库的角色表启动时改到内部前缀
#[test]
fn legacy_privilege_tables_are_renamed_on_start() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","database":"system","table":"sys_roles","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","database":"system","table":"sys_roles","row":{"id":1,"name":"admin"}}),
    )?;
    drop(c);

    let system_dir = data.path().join("system");
    assert!(
        system_dir.join("sys_roles.db").exists(),
        "老数据文件要先生成"
    );

    let c = start_server_in(data.path());

    let described: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","database":"system","table":"__system_roles"}"#,
    ))?;
    assert_eq!(described["status"], "schema", "{described}");
    let rows: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"scan","database":"system","table":"__system_roles"}"#,
    ))?;
    assert_eq!(
        rows["rows"],
        serde_json::json!([{"id":1,"name":"admin"}]),
        "行要跟着改名走"
    );
    let old: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"describe_table","database":"system","table":"sys_roles"}"#,
    ))?;
    assert_eq!(old["status"], "error", "旧名不该还在：{old}");
    assert!(
        system_dir.join("__system_roles.db").exists(),
        "数据文件要改名"
    );
    assert!(
        !system_dir.join("sys_roles.db").exists(),
        "老数据文件要改掉"
    );
    Ok(())
}

/// 角色与授权表能被请求通道读到，账号表不能
#[test]
fn privilege_tables_are_reachable_but_account_table_is_not()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","database":"system","table":"__system_roles","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","database":"system","table":"__system_grant_options","columns":[{"name":"id","ty":"int"},{"name":"role","ty":"str"}]}),
    )?;
    let scanned: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"scan","database":"system","table":"__system_roles"}"#,
    ))?;
    assert_eq!(scanned["status"], "rows", "{scanned}");
    let options: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"scan","database":"system","table":"__system_grant_options"}"#,
    ))?;
    assert_eq!(options["status"], "rows", "{options}");
    let denied: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"scan","database":"system","table":"__system_users"}"#,
    ))?;
    assert_eq!(denied["status"], "error", "{denied}");
    assert!(
        denied["message"]
            .as_str()
            .unwrap_or("")
            .contains("reserved system table"),
        "{denied}"
    );
    let listed: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"list_tables","database":"system"}"#))?;
    let tables: Vec<&str> = listed["tables"]
        .as_array()
        .ok_or("missing tables")?
        .iter()
        .map(|one| one.as_str().unwrap_or(""))
        .collect();
    assert!(
        tables.contains(&"__system_roles"),
        "授权表要在字典里: {listed}"
    );
    assert!(
        tables.contains(&"__system_grant_options"),
        "转授权表要在字典里: {listed}"
    );
    assert!(
        !tables.contains(&"__system_users"),
        "账号表不能露面: {listed}"
    );
    Ok(())
}
