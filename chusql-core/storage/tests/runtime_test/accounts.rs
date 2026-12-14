use super::*;

// 账号和身份迁移、引导及持久化。

/// 读取并校验身份命令响应
fn account_response(
    c: &Storage,
    request: serde_json::Value,
) -> Result<serde_json::Value, Box<dyn std::error::Error>> {
    let response: serde_json::Value = serde_json::from_str(&send(c, &request.to_string()))?;
    assert_eq!(response["status"], "accounts", "{response}");
    Ok(response)
}

/// 引导保留已用身份编号
#[test]
fn bootstrap_respects_previous_identity_ids() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    send(
        &c,
        r#"{"method":"account_create","user":"alice","password_hash":"hash"}"#,
    );
    let deleted: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"account_drop","user":"alice"}"#))?;
    assert_eq!(deleted["accounts"], serde_json::json!([]));
    send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash"}"#,
    );
    let seeded: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"accounts_list"}"#))?;
    assert_eq!(seeded["accounts"][0]["id"], 2);
    Ok(())
}

/// 旧账号日志迁移只提升初始管理员
#[test]
fn legacy_account_wal_migrates_without_promoting_other_names()
-> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::wal::Wal;
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","database":"system","table":"__system_roles","columns":[{"name":"name","ty":"str"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","database":"system","table":"__system_roles","row":{"name":"reader"}}),
    )?;
    drop(c);
    let path = data.path().join("system/wal.log");
    let lsn = Wal::new(&path).read_checkpoint()?.unwrap_or(0) + 1;
    let legacy = serde_json::json!([
        {"id":7,"user":"owner","password_hash":"owner-hash","revision":3,"registered_at":"2020-01-01 00:00:00","last_login_at":null},
        {"id":9,"user":"alice","password_hash":"alice-hash","revision":2,"registered_at":"2020-01-02 00:00:00","last_login_at":null}
    ]);
    let table = b"__system_users";
    let mut body = lsn.to_le_bytes().to_vec();
    body.push(6);
    body.extend_from_slice(&(table.len() as u16).to_le_bytes());
    body.extend_from_slice(table);
    body.extend_from_slice(&serde_json::to_vec(&legacy)?);
    let mut frame = (body.len() as u32).to_le_bytes().to_vec();
    frame.extend_from_slice(&body);
    std::fs::write(&path, frame)?;
    let c = start_server_in(data.path());
    let wrong = send(
        &c,
        r#"{"method":"identity_initialize","administrator":"missing"}"#,
    );
    assert!(wrong.contains("last enabled login superuser"), "{wrong}");
    let migrated: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"identity_initialize","administrator":"owner"}"#,
    ))?;
    assert_eq!(migrated["status"], "accounts", "{migrated}");
    assert_eq!(migrated["accounts"][0]["id"], 7);
    assert_eq!(migrated["accounts"][0]["is_superuser"], true);
    assert_eq!(migrated["accounts"][0]["password_hash"], "owner-hash");
    assert_eq!(migrated["accounts"][1]["is_superuser"], false);
    assert_eq!(migrated["accounts"][2]["user"], "reader");
    assert_eq!(migrated["accounts"][2]["id"], 10);
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(
            &c,
            r#"{"method":"identity_initialize","administrator":"alice"}"#
        ))?,
        migrated
    );
    Ok(())
}

/// 旧身份目录多余的认证列会被删除
#[test]
fn legacy_identity_schema_columns_are_dropped() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    drop(c);

    let path = data.path().join("system/catalog.json");
    let mut catalog: serde_json::Value = serde_json::from_slice(&std::fs::read(&path)?)?;
    catalog["tables"]["__system_identities"]["columns"]
        .as_array_mut()
        .unwrap()
        .push(serde_json::json!({"name":"allow_sudo_auth","ty":"bool","nullable":false}));
    std::fs::write(&path, serde_json::to_vec(&catalog)?)?;
    let c = start_server_in(data.path());
    let upgraded = account_response(
        &c,
        serde_json::json!({"method":"identity_initialize","administrator":"root"}),
    )?;
    assert!(
        upgraded["accounts"]
            .as_array()
            .unwrap()
            .iter()
            .all(|a| a.get("allow_sudo_auth").is_none())
    );
    let catalog: serde_json::Value = serde_json::from_slice(&std::fs::read(&path)?)?;
    assert!(
        catalog["tables"]["__system_identities"]["columns"]
            .as_array()
            .unwrap()
            .iter()
            .all(|column| column["name"] != "allow_sudo_auth")
    );
    Ok(())
}

/// 身份属性重启保留且禁止删除最后管理员
#[test]
fn identity_attributes_survive_restart_and_protect_superuser()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash"}"#,
    );
    let created: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"role_create","user":"Reader"}"#))?;
    assert_eq!(created["status"], "accounts", "{created}");
    assert_eq!(created["accounts"][1]["can_login"], false);
    assert_eq!(created["accounts"][1]["enabled"], true);
    for change in [
        serde_json::json!({"enabled":false}),
        serde_json::json!({"can_login":false}),
        serde_json::json!({"is_superuser":false}),
    ] {
        let mut request = change;
        request["method"] = "identity_alter".into();
        request["user"] = "root".into();
        let denied = send(&c, &request.to_string());
        assert!(denied.contains("last enabled login superuser"), "{denied}");
    }
    let collision = send(
        &c,
        r#"{"method":"account_create","user":"READER","password_hash":"hash"}"#,
    );
    assert!(collision.contains("already exists"), "{collision}");
    let changed: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"identity_alter","user":"reader","can_login":true,"is_superuser":true}"#,
    ))?;
    assert_eq!(changed["accounts"][1]["revision"], 2);
    drop(c);
    let c = start_server_in(data.path());
    let restored: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"accounts_list"}"#))?;
    assert_eq!(restored, changed);
    let denied = send(
        &c,
        r#"{"method":"scan","database":"system","table":"__system_identities"}"#,
    );
    assert!(denied.contains("reserved system table"), "{denied}");
    Ok(())
}

/// 旧角色迁移与重名拒绝不破坏原数据
#[test]
fn identity_migration_preserves_roles_and_rejects_collisions()
-> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash"}"#,
    );
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","database":"system","table":"__system_roles","columns":[{"name":"name","ty":"str"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert","database":"system","table":"__system_roles","row":{"name":"root"}}),
    )?;
    let before = send(&c, r#"{"method":"accounts_list"}"#);
    let rejected = send(
        &c,
        r#"{"method":"identity_initialize","administrator":"root"}"#,
    );
    assert!(
        rejected.contains("identity name collision: root"),
        "{rejected}"
    );
    assert_eq!(send(&c, r#"{"method":"accounts_list"}"#), before);
    request_ok(
        &c,
        serde_json::json!({"method":"replace_all","database":"system","table":"__system_roles","rows":[{"name":"reader"}]}),
    )?;
    let migrated: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"identity_initialize","administrator":"root"}"#,
    ))?;
    assert_eq!(migrated["accounts"][1]["user"], "reader");
    assert_eq!(migrated["accounts"][1]["can_login"], false);
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(
            &c,
            r#"{"method":"identity_initialize","administrator":"reader"}"#
        ))?,
        migrated
    );
    Ok(())
}

/// 删除身份清理授权并在恢复后保留编号上界
#[test]
fn identity_drop_cleanup_replays_without_reusing_ids() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash"}"#,
    );
    send(&c, r#"{"method":"role_create","user":"reader"}"#);
    for table in [
        "__system_grants",
        "__system_grant_options",
        "__system_members",
    ] {
        request_ok(
            &c,
            serde_json::json!({"method":"create_table","database":"system","table":table,"columns":[{"name":"role","ty":"str"},{"name":"member","ty":"str"}]}),
        )?;
        request_ok(
            &c,
            serde_json::json!({"method":"insert","database":"system","table":table,"row":{"role":"reader","member":"root"}}),
        )?;
    }
    std::fs::create_dir(data.path().join("system/catalog.json.pending"))?;
    let failed = send(&c, r#"{"method":"account_drop","user":"reader"}"#);
    assert!(failed.contains("error"), "{failed}");
    drop(c);
    std::fs::remove_dir(data.path().join("system/catalog.json.pending"))?;
    let c = start_server_in(data.path());
    for table in [
        "__system_grants",
        "__system_grant_options",
        "__system_members",
    ] {
        let rows: serde_json::Value = serde_json::from_str(&send(
            &c,
            &serde_json::json!({"method":"scan","database":"system","table":table}).to_string(),
        ))?;
        assert_eq!(rows["rows"], serde_json::json!([]));
    }
    let recreated: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"role_create","user":"reader"}"#))?;
    assert_eq!(recreated["accounts"][1]["id"], 3);
    Ok(())
}

/// 账号增改删，且普通列表接口看不到账号表
#[test]
fn account_create_reset_drop_and_hidden_from_ordinary_api() -> Result<(), Box<dyn std::error::Error>>
{
    let (c, _data) = start_server();
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(&c, r#"{"method":"accounts_list"}"#))?["accounts"],
        serde_json::json!([])
    );
    let create = r#"{"method":"account_create","user":"Alice","password_hash":"hash-one"}"#;
    let created: serde_json::Value = serde_json::from_str(&send(&c, create))?;
    assert_eq!(created["accounts"].as_array().map(Vec::len), Some(1));
    assert_eq!(created["accounts"][0]["user"], "alice");
    assert_eq!(created["accounts"][0]["revision"], 1);
    assert_eq!(created["accounts"][0].get("administrator"), None);
    assert!(send(&c, create).contains("already exists"));
    let reset = r#"{"method":"account_reset","user":"alice","password_hash":"hash-two"}"#;
    let changed: serde_json::Value = serde_json::from_str(&send(&c, reset))?;
    assert_eq!(changed["accounts"][0]["revision"], 2);
    assert_eq!(changed["accounts"][0]["password_hash"], "hash-two");
    assert!(
        send(
            &c,
            r#"{"method":"account_reset","user":"nobody","password_hash":"hash-x"}"#
        )
        .contains("unknown account")
    );
    assert!(send(&c, r#"{"method":"account_drop","user":"nobody"}"#).contains("unknown account"));
    let dropped: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"account_drop","user":"alice"}"#))?;
    assert_eq!(dropped["accounts"].as_array().map(Vec::len), Some(0));
    let empty: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"accounts_list"}"#))?;
    assert_eq!(empty["accounts"], serde_json::json!([]));
    for method in ["list_tables", "list_catalog"] {
        let result = send(&c, &serde_json::json!({"method":method}).to_string());
        assert!(!result.contains("__system_users"), "{result}");
    }
    Ok(())
}

/// 账号快照 WAL 重放两次不产生重复账号
#[test]
fn account_snapshot_replays_twice_without_duplicating_accounts()
-> Result<(), Box<dyn std::error::Error>> {
    use chusql_core_storage::{
        protocol::Account,
        wal::{Wal, WalOp},
    };
    let (c, data) = start_server();
    let initial = send(
        &c,
        r#"{"method":"account_create","user":"alice","password_hash":"hash-one"}"#,
    );
    assert!(initial.contains("accounts"), "{initial}");
    let changed: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"account_reset","user":"alice","password_hash":"hash-two"}"#,
    ))?;
    let accounts: Vec<Account> = serde_json::from_value(changed["accounts"].clone())?;
    drop(c);
    for _ in 0..2 {
        let wal = Wal::new(data.path().join("system/wal.log"));
        wal.truncate()?;
        wal.append(&WalOp::Accounts {
            accounts: accounts.clone(),
            removed: Vec::new(),
            migrate_roles: false,
        })?;
        drop(wal);
        std::fs::write(data.path().join("system/__system_users.idx"), b"torn index")?;
        std::fs::write(data.path().join("system/__system_users.db"), b"torn heap")?;
        let c = start_server_in(data.path());
        let actual: serde_json::Value =
            serde_json::from_str(&send(&c, r#"{"method":"accounts_list"}"#))?;
        assert_eq!(actual, changed);
        assert_eq!(
            std::fs::metadata(data.path().join("system/wal.log"))?.len(),
            0
        );
        drop(c);
    }
    Ok(())
}

/// 账号操作失败时保留 WAL 并挡住写入
#[test]
fn account_failure_preserves_wal_and_blocks_writes() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    std::fs::create_dir(data.path().join("system/catalog.json.pending"))?;
    let result = send(
        &c,
        r#"{"method":"account_create","user":"alice","password_hash":"hash-one"}"#,
    );
    assert!(result.contains("error"), "{result}");
    assert!(std::fs::metadata(data.path().join("system/wal.log"))?.len() > 0);
    for request in [
        r#"{"method":"accounts_list"}"#,
        r#"{"method":"account_create","user":"bob","password_hash":"hash-two"}"#,
    ] {
        assert!(send(&c, request).contains("recovery required"), "{request}");
    }
    let created = send(
        &c,
        r#"{"method":"create_table","table":"business","columns":[{"name":"id","ty":"int"}]}"#,
    );
    assert!(created.contains(r#""status":"ok""#), "{created}");
    drop(c);
    std::fs::remove_dir(data.path().join("system/catalog.json.pending"))?;
    let c = start_server_in(data.path());
    let recovered = send(&c, r#"{"method":"accounts_list"}"#);
    assert!(recovered.contains("hash-one"), "{recovered}");
    let status: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"system_status"}"#))?;
    assert!(
        status["last_lsn"].as_u64().unwrap_or(0) >= 1,
        "重放后检查点要推进: {status}"
    );
    Ok(())
}

/// 账号文件已存在时拒绝建账号
#[test]
fn account_create_rejects_reserved_file_collision() -> std::io::Result<()> {
    let data = tempfile::tempdir()?;
    let c = open_storage(&write_config(data.path()));
    std::fs::write(data.path().join("system/__system_users.db"), b"existing")?;
    let result = send(
        &c,
        r#"{"method":"account_create","user":"alice","password_hash":"hash-one"}"#,
    );
    assert!(result.contains("collision"), "{result}");
    assert_eq!(
        std::fs::read(data.path().join("system/__system_users.db"))?,
        b"existing"
    );
    Ok(())
}

/// 超长密码哈希在写 WAL 之前就被拒
#[test]
fn oversized_account_hash_is_rejected_before_wal() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    let result = send(
        &c,
        &serde_json::json!({"method":"account_create", "user":"alice",
        "password_hash":"a".repeat(300)})
        .to_string(),
    );
    assert!(result.contains("invalid account credential"), "{result}");
    let wal = data.path().join("system/wal.log");
    assert_eq!(
        if wal.exists() {
            std::fs::metadata(&wal)?.len()
        } else {
            0
        },
        0
    );
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&send(&c, r#"{"method":"accounts_list"}"#))?["accounts"],
        serde_json::json!([])
    );
    Ok(())
}

/// 空哈希表示免密，允许建立
#[test]
fn account_create_accepts_empty_hash() -> std::io::Result<()> {
    let (c, _data) = start_server();
    let created: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"account_create","user":"root","password_hash":""}"#,
    ))?;
    assert_eq!(
        created["accounts"][0]["password_hash"],
        serde_json::json!("")
    );
    let listed = send(&c, r#"{"method":"accounts_list"}"#);
    assert!(listed.contains("root"), "{listed}");
    Ok(())
}

/// 字典里已有同名普通表时拒绝建账号
#[test]
fn account_create_rejects_existing_ordinary_catalog_entry() -> std::io::Result<()> {
    let data = tempfile::tempdir()?;
    let mut catalog = chusql_core_storage::catalog::Catalog::default();
    catalog.create_table("__system_users", Vec::new())?;
    std::fs::create_dir(data.path().join("system"))?;
    catalog.save(data.path().join("system/catalog.json"))?;
    let c = open_storage(&write_config(data.path()));
    let result = send(
        &c,
        r#"{"method":"account_create","user":"alice","password_hash":"hash-one"}"#,
    );
    assert!(result.contains("collision"), "{result}");
    Ok(())
}

/// 没引导过就不能动账号
#[test]
fn account_requests_require_bootstrap() -> std::io::Result<()> {
    let data = tempfile::tempdir()?;
    let c = open_storage(&write_config(data.path()));
    let status = send(&c, r#"{"method":"system_status"}"#);
    assert!(status.contains(r#""initialized":false"#), "{status}");
    for request in [
        r#"{"method":"accounts_list"}"#,
        r#"{"method":"account_create","user":"alice","password_hash":"hash-one"}"#,
    ] {
        let result = send(&c, request);
        assert!(result.contains("csql-bootstrap"), "{request}: {result}");
    }
    Ok(())
}

/// 引导幂等：再跑一次不改已有管理员的口令
#[test]
fn bootstrap_is_idempotent_and_keeps_the_password() -> std::io::Result<()> {
    let data = tempfile::tempdir()?;
    let c = open_storage(&write_config(data.path()));
    let created = send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash-one"}"#,
    );
    assert!(created.contains(r#""initialized":true"#), "{created}");
    let again = send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash-two"}"#,
    );
    assert!(again.contains(r#""initialized":true"#), "{again}");
    let listed = send(&c, r#"{"method":"accounts_list"}"#);
    assert!(listed.contains("hash-one"), "{listed}");
    assert!(!listed.contains("hash-two"), "{listed}");
    assert_eq!(
        std::fs::metadata(data.path().join("system/wal.log"))?.len(),
        0
    );
    Ok(())
}

/// 引导程序不给已经播过种的表塞新账号
#[test]
fn bootstrap_does_not_add_an_account_to_a_seeded_table() -> std::io::Result<()> {
    let data = tempfile::tempdir()?;
    let c = open_storage(&write_config(data.path()));
    send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash-one"}"#,
    );
    let sneaky = send(
        &c,
        r#"{"method":"bootstrap_system","user":"eve","password_hash":"raw-hash"}"#,
    );
    assert!(sneaky.contains(r#""initialized":true"#), "{sneaky}");
    let listed = send(&c, r#"{"method":"accounts_list"}"#);
    assert!(!listed.contains("eve"), "{listed}");
    assert!(listed.contains("hash-one"), "{listed}");
    Ok(())
}

/// 空表还能被重新播种：先只建表，再补管理员
#[test]
fn bootstrap_seeds_an_empty_account_table() -> std::io::Result<()> {
    let data = tempfile::tempdir()?;
    let c = open_storage(&write_config(data.path()));
    let bare = send(&c, r#"{"method":"bootstrap_system"}"#);
    assert!(bare.contains(r#""initialized":true"#), "{bare}");
    let empty = send(&c, r#"{"method":"accounts_list"}"#);
    assert!(empty.contains(r#""accounts":[]"#), "{empty}");
    let seeded = send(
        &c,
        r#"{"method":"bootstrap_system","user":"root","password_hash":"hash-again"}"#,
    );
    assert!(seeded.contains(r#""initialized":true"#), "{seeded}");
    let listed = send(&c, r#"{"method":"accounts_list"}"#);
    assert!(listed.contains("hash-again"), "{listed}");
    Ok(())
}

/// 账号表落盘类型与索引，登录盖时间戳
#[test]
fn account_table_uses_typed_columns_and_stamps_login() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();

    let created: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"account_create","user":"alice","password_hash":"hash"}"#,
    ))?;
    assert_eq!(created["status"], "accounts", "{}", created);
    let account = &created["accounts"][0];
    assert_eq!(account["user"], "alice");
    assert_eq!(account["id"], 1);
    assert_eq!(
        account["registered_at"].as_str().unwrap_or("").len(),
        19,
        "注册时间要写成 timestamp: {}",
        account
    );
    assert!(
        account["last_login_at"].is_null(),
        "还没登录过: {}",
        account
    );

    let catalog: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(
        data.path().join("system/catalog.json"),
    )?)?;
    let credential_columns = &catalog["tables"]["__system_users"]["columns"];
    assert_eq!(
        credential_columns
            .as_array()
            .ok_or("missing credentials")?
            .iter()
            .map(|c| c["name"].as_str().unwrap_or(""))
            .collect::<Vec<_>>(),
        vec!["id", "password_hash"]
    );
    let entry = &catalog["tables"]["__system_identities"];
    let columns = entry["columns"].as_array().ok_or("missing columns")?;
    let names: Vec<&str> = columns
        .iter()
        .map(|col| col["name"].as_str().unwrap_or(""))
        .collect();
    assert_eq!(
        names,
        vec![
            "id",
            "user",
            "can_login",
            "is_superuser",
            "system_catalog_manager",
            "enabled",
            "identity_version",
            "registered_at",
            "last_login_at",
            "revision"
        ]
    );
    let types: Vec<&str> = columns
        .iter()
        .map(|col| col["ty"].as_str().unwrap_or(""))
        .collect();
    assert_eq!(
        types,
        vec![
            "int",
            "varchar(64)",
            "bool",
            "bool",
            "bool",
            "bool",
            "int",
            "timestamp",
            "timestamp",
            "int"
        ]
    );
    assert_eq!(columns[0]["primary_key"], true, "id 是主键");
    assert_eq!(columns[0]["nullable"], false);
    assert_eq!(columns[1]["unique"], true, "用户名唯一");
    let indexes = entry["indexes"].as_array().ok_or("missing indexes")?;
    assert!(
        indexes.iter().any(|i| i["column"] == "user"),
        "用户名索引要写进字典: {}",
        entry
    );

    let login: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"account_login","user":"alice"}"#))?;
    assert_eq!(login["status"], "accounts", "{}", login);
    let stamp = login["accounts"][0]["last_login_at"].as_str().unwrap_or("");
    assert_eq!(stamp.len(), 19, "登录要盖时间戳: {}", login);
    Ok(())
}
