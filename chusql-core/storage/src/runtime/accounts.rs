use super::Server;
use crate::catalog::Catalog;
use crate::heap::HeapTable;
use crate::protocol::{
    Account, IDENTITIES_TABLE, Request, Response, Row, SchemaColumn, TYPES_TABLE, USERS_TABLE,
};
use crate::wal::WalOp;
use std::collections::HashMap;
use std::sync::atomic::Ordering;

// 管理账号、身份、权限快照和内置类型表。

impl Server {
    /// 读取受保护的对象权限快照
    pub(super) fn object_acl_read(&self) -> std::io::Result<Vec<Row>> {
        if !self.table_exists("__system_object_acl")? {
            return Ok(Vec::new());
        }
        let rows = self.with_existing_table("__system_object_acl", |table| table.scan())?;
        let mut payload = String::new();
        for (index, row) in rows.iter().enumerate() {
            if row.get("id").and_then(|value| value.as_u64()) != Some(index as u64 + 1) {
                return Err(std::io::Error::other("invalid object ACL chunk sequence"));
            }
            payload.push_str(
                row.get("payload")
                    .and_then(|value| value.as_str())
                    .ok_or_else(|| std::io::Error::other("invalid object ACL chunk"))?,
            );
        }
        if rows.is_empty() {
            return Err(std::io::Error::other("empty object ACL snapshot"));
        }
        Ok(vec![
            serde_json::from_value(serde_json::json!({"id":1,"payload":payload}))
                .map_err(std::io::Error::other)?,
        ])
    }

    /// 比较并原子替换对象权限快照
    pub(super) fn object_acl_replace(
        &self,
        expected: Option<&str>,
        payload: &str,
    ) -> std::io::Result<()> {
        let rows = self.object_acl_read()?;
        let current = rows
            .first()
            .and_then(|row| row.get("payload"))
            .and_then(|value| value.as_str());
        if current != expected {
            return Err(std::io::Error::other("object ACL changed concurrently"));
        }
        let _: serde_json::Value = serde_json::from_str(payload).map_err(std::io::Error::other)?;
        let mut ops = Vec::new();
        if !self.table_exists("__system_object_acl")? {
            ops.push(WalOp::CreateTable {
                table: "__system_object_acl".into(),
                columns: vec![
                    SchemaColumn {
                        name: "id".into(),
                        ty: "int".into(),
                        ..Default::default()
                    },
                    SchemaColumn {
                        name: "payload".into(),
                        ty: "str".into(),
                        ..Default::default()
                    },
                ],
                object_id: None,
            });
        }
        let chars: Vec<char> = payload.chars().collect();
        let rows = chars
            .chunks(256)
            .enumerate()
            .map(|(index, chunk)| {
                serde_json::from_value(
                    serde_json::json!({"id":index + 1,"payload":chunk.iter().collect::<String>()}),
                )
                .map_err(std::io::Error::other)
            })
            .collect::<std::io::Result<Vec<Row>>>()?;
        ops.push(WalOp::ReplaceAll {
            table: "__system_object_acl".into(),
            rows,
        });
        self.group_via_wal(&ops)
    }

    /// 账号表是否已登记为系统表
    fn account_table_ready(&self) -> std::io::Result<bool> {
        use std::io::{Error, ErrorKind};
        let registered = {
            let c = self
                .catalog
                .lock()
                .map_err(|_| Error::other("catalog lock poisoned"))?;
            match c.describe(IDENTITIES_TABLE) {
                Some(schema) if !schema.system => {
                    return Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "reserved identity table collision",
                    ));
                }
                None if self.table_path(IDENTITIES_TABLE).exists()
                    || self.index_path(IDENTITIES_TABLE, "id").exists() =>
                {
                    return Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "reserved identity file collision",
                    ));
                }
                _ => {}
            }
            c.describe(USERS_TABLE).map(|schema| schema.system)
        };
        match registered {
            Some(true) => Ok(true),
            Some(false) => Err(Error::new(
                ErrorKind::AlreadyExists,
                "reserved account table collision",
            )),
            None => {
                if self.table_path(USERS_TABLE).exists()
                    || self.index_path(USERS_TABLE, "id").exists()
                {
                    Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "reserved account file collision",
                    ))
                } else {
                    Ok(false)
                }
            }
        }
    }

    /// 读取系统初始化状态与检查点 LSN
    pub(super) fn system_status(&self) -> std::io::Result<Response> {
        let initialized = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
            .describe(USERS_TABLE)
            .is_some_and(|schema| schema.system);
        let last_lsn = self.wal.read_checkpoint()?.unwrap_or(0);
        Ok(Response::System {
            initialized,
            last_lsn,
        })
    }

    /// 读账号表；表没登记或数据文件缺失都算错
    pub(super) fn load_accounts(&self) -> std::io::Result<Vec<Account>> {
        use std::io::Error;
        if !self.table_path(USERS_TABLE).exists() {
            return Err(Error::other("missing account data"));
        }
        let unified = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?
            .describe(IDENTITIES_TABLE)
            .is_some();
        if unified {
            let credentials = self.with_existing_table(USERS_TABLE, |t| t.scan())?;
            let identities = self.with_existing_table(IDENTITIES_TABLE, |t| t.scan())?;
            return identities
                .into_iter()
                .map(|mut row| {
                    for field in ["can_login", "is_superuser", "enabled"] {
                        if row
                            .get(field)
                            .and_then(serde_json::Value::as_bool)
                            .is_none()
                        {
                            return Err(Error::other("invalid identity attributes"));
                        }
                    }
                    let id = row
                        .get("id")
                        .and_then(serde_json::Value::as_i64)
                        .ok_or_else(|| Error::other("invalid identity record"))?;
                    let credential = credentials
                        .iter()
                        .find(|r| r.get("id").and_then(serde_json::Value::as_i64) == Some(id))
                        .ok_or_else(|| Error::other("missing identity credential"))?;
                    row.insert(
                        "password_hash".into(),
                        credential
                            .get("password_hash")
                            .cloned()
                            .ok_or_else(|| Error::other("invalid identity credential"))?,
                    );
                    decode_account_row(&row)
                })
                .collect();
        }
        let mut accounts: Vec<Account> = self
            .with_existing_table(USERS_TABLE, |t| t.scan())?
            .iter()
            .map(decode_account_row)
            .collect::<std::io::Result<_>>()?;
        for account in accounts.iter_mut() {
            normalize_account(account);
        }
        Ok(accounts)
    }

    /// 引导系统目录：建账号表，空表才补管理员
    pub(super) fn bootstrap_system(
        &self,
        user: Option<&str>,
        password_hash: Option<&str>,
    ) -> std::io::Result<Vec<Account>> {
        use std::io::Error;
        let _guard = self
            .write_lock
            .lock()
            .map_err(|_| Error::other("write lock poisoned"))?;
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(Error::other("storage recovery required"));
        }
        let initialized = self.account_table_ready()?;
        let mut accounts = if initialized {
            self.load_accounts()?
        } else {
            Vec::new()
        };
        let mut changed = !initialized;
        if let Some(user) = user {
            let name = account_name(user)?;
            // 表里已经有行就不再补人：引导程序只在空表上播种，
            // 免得有人拿 storage 透传绕过账号接口往里塞一个已知口令的账号
            if accounts.is_empty() && !accounts.iter().any(|a| a.user == name) {
                let id = accounts
                    .iter()
                    .map(|a| a.id)
                    .max()
                    .unwrap_or(0)
                    .max(
                        self.catalog
                            .lock()
                            .map_err(|_| Error::other("catalog lock poisoned"))?
                            .identity_high_water,
                    )
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account id exhausted"))?;
                let mut administrator =
                    new_account(id, &name, password_hash.unwrap_or_default().to_string())?;
                administrator.is_superuser = true;
                accounts.push(administrator);
                changed = true;
            }
        }
        if !changed {
            return Ok(accounts);
        }
        for row in account_rows(&accounts)? {
            HeapTable::encode_row(&row, self.cfg.page_size)?;
        }
        let op = WalOp::Accounts {
            accounts: accounts.clone(),
            removed: Vec::new(),
            migrate_roles: false,
        };
        self.group_via_wal(std::slice::from_ref(&op))?;
        Ok(accounts)
    }

    /// 账号读写共享串行持久化边界
    pub(super) fn accounts_request(&self, request: Request) -> std::io::Result<Vec<Account>> {
        use std::io::{Error, ErrorKind};
        let _guard = self
            .write_lock
            .lock()
            .map_err(|_| Error::other("write lock poisoned"))?;
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(Error::other("storage recovery required"));
        }
        if !self.account_table_ready()? {
            return Err(Error::other(
                "system catalog is not initialized; run csql-bootstrap",
            ));
        }
        let mut accounts = self.load_accounts()?;
        let request = match request {
            Request::CatalogManage { command } => {
                let target = match command.as_ref() {
                    Request::AccountCreate { user, .. }
                    | Request::AccountReset { user, .. }
                    | Request::AccountDrop { user }
                    | Request::IdentityAlter {
                        user,
                        is_superuser: None,
                        system_catalog_manager: None,
                        ..
                    } => Some(account_name(user)?),
                    Request::AccountsList => None,
                    _ => {
                        return Err(Error::other(
                            "superuser required for this catalog operation",
                        ));
                    }
                };
                if accounts.iter().any(|a| {
                    target.as_ref() == Some(&a.user) && (a.is_superuser || a.system_catalog_manager)
                }) {
                    return Err(Error::other(
                        "superuser required to manage privileged identities",
                    ));
                }
                *command
            }
            other => other,
        };
        let mut names = std::collections::HashSet::new();
        let mut ids = std::collections::HashSet::new();
        for account in &mut accounts {
            let name = account_name(&account.user)?;
            if !names.insert(name.clone()) || account.id < 1 || !ids.insert(account.id) {
                return Err(Error::other("invalid or duplicate identity record"));
            }
            if account.identity_version == 0 {
                account.user = name;
            }
        }
        let previous = accounts.clone();
        let migrate_roles = matches!(request, Request::IdentityInitialize { .. });
        if !migrate_roles && !matches!(request, Request::AccountsList) {
            let legacy_exists = self
                .catalog
                .lock()
                .map_err(|_| Error::other("catalog lock poisoned"))?
                .describe("__system_roles")
                .is_some();
            if legacy_exists
                && !self
                    .with_existing_table("__system_roles", |t| t.scan())?
                    .is_empty()
            {
                return Err(Error::other("identity migration required"));
            }
        }
        let had_superuser = accounts
            .iter()
            .any(|a| a.enabled && a.can_login && a.is_superuser);
        match request {
            Request::AccountsList => return Ok(accounts),
            Request::IdentityInitialize { administrator } => {
                for account in &mut accounts {
                    if account.identity_version == 0 {
                        account.is_superuser = account.user == administrator.to_ascii_lowercase();
                        account.identity_version = 1;
                    }
                }
                let legacy_roles = "__system_roles";
                let exists = self
                    .catalog
                    .lock()
                    .map_err(|_| Error::other("catalog lock poisoned"))?
                    .describe(legacy_roles)
                    .is_some();
                if exists {
                    for row in self.with_existing_table(legacy_roles, |t| t.scan())? {
                        let name = account_name(
                            row.get("name")
                                .and_then(serde_json::Value::as_str)
                                .ok_or_else(|| Error::other("invalid legacy role"))?,
                        )?;
                        if accounts.iter().any(|a| a.user == name) {
                            return Err(Error::other(format!("identity name collision: {name}")));
                        }
                        let id = accounts
                            .iter()
                            .map(|a| a.id)
                            .max()
                            .unwrap_or(0)
                            .max(
                                self.catalog
                                    .lock()
                                    .map_err(|_| Error::other("catalog lock poisoned"))?
                                    .identity_high_water,
                            )
                            .checked_add(1)
                            .ok_or_else(|| Error::other("account id exhausted"))?;
                        let mut role = new_account(id, &name, String::new())?;
                        role.can_login = false;
                        accounts.push(role);
                    }
                }
                if !accounts.is_empty() {
                    require_superuser(&accounts)?;
                }
                let schema_ready = {
                    let catalog = self
                        .catalog
                        .lock()
                        .map_err(|_| Error::other("catalog lock poisoned"))?;
                    catalog
                        .describe(IDENTITIES_TABLE)
                        .is_some_and(|schema| schema.columns == identity_columns())
                };
                if schema_ready && previous == accounts {
                    return Ok(accounts);
                }
            }
            Request::AccountCreate {
                user,
                password_hash,
            } => {
                let name = account_name(&user)?;
                if name == "public" {
                    return Err(Error::other("public is reserved for default privileges"));
                }
                if accounts.iter().any(|a| a.user == name) {
                    return Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "account already exists",
                    ));
                }
                let id = accounts
                    .iter()
                    .map(|a| a.id)
                    .max()
                    .unwrap_or(0)
                    .max(
                        self.catalog
                            .lock()
                            .map_err(|_| Error::other("catalog lock poisoned"))?
                            .identity_high_water,
                    )
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account id exhausted"))?;
                accounts.push(new_account(id, &name, password_hash)?);
            }
            Request::RoleCreate { user } => {
                let name = account_name(&user)?;
                if name == "public" {
                    return Err(Error::other("public is reserved for default privileges"));
                }
                if accounts.iter().any(|a| a.user == name) {
                    return Err(Error::new(
                        ErrorKind::AlreadyExists,
                        "identity already exists",
                    ));
                }
                let id = accounts
                    .iter()
                    .map(|a| a.id)
                    .max()
                    .unwrap_or(0)
                    .max(
                        self.catalog
                            .lock()
                            .map_err(|_| Error::other("catalog lock poisoned"))?
                            .identity_high_water,
                    )
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account id exhausted"))?;
                let mut role = new_account(id, &name, String::new())?;
                role.can_login = false;
                accounts.push(role);
            }
            Request::IdentityAlter {
                user,
                can_login,
                is_superuser,
                enabled,
                system_catalog_manager,
            } => {
                let name = account_name(&user)?;
                let account = accounts
                    .iter_mut()
                    .find(|a| a.user == name)
                    .ok_or_else(|| Error::new(ErrorKind::NotFound, "unknown account"))?;
                account.can_login = can_login.unwrap_or(account.can_login);
                account.is_superuser = is_superuser.unwrap_or(account.is_superuser);
                account.enabled = enabled.unwrap_or(account.enabled);
                account.system_catalog_manager =
                    system_catalog_manager.unwrap_or(account.system_catalog_manager);
                account.revision = account
                    .revision
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account revision exhausted"))?;
                if had_superuser {
                    require_superuser(&accounts)?;
                }
            }
            Request::AccountReset {
                user,
                password_hash,
            } => {
                let name = account_name(&user)?;
                validate_account_hash(&password_hash)?;
                let account = accounts
                    .iter_mut()
                    .find(|a| a.user == name)
                    .ok_or_else(|| Error::new(ErrorKind::NotFound, "unknown account"))?;
                account.revision = account
                    .revision
                    .checked_add(1)
                    .ok_or_else(|| Error::other("account revision exhausted"))?;
                account.password_hash = password_hash;
            }
            Request::AccountLogin { user, at } => {
                let name = account_name(&user)?;
                let stamp = at.unwrap_or_else(now_stamp);
                let account = accounts
                    .iter_mut()
                    .find(|a| a.user == name)
                    .ok_or_else(|| Error::new(ErrorKind::NotFound, "unknown account"))?;
                if !account.enabled || !account.can_login {
                    return Err(Error::other("identity cannot login"));
                }
                account.last_login_at = Some(stamp);
            }
            Request::AccountDrop { user } => {
                let name = account_name(&user)?;
                let before = accounts.len();
                accounts.retain(|a| a.user != name);
                if accounts.len() == before {
                    return Err(Error::new(ErrorKind::NotFound, "unknown account"));
                }
                if had_superuser {
                    require_superuser(&accounts)?;
                }
            }
            _ => return Err(Error::other("unexpected account request")),
        }
        for row in account_rows(&accounts)?
            .into_iter()
            .chain(identity_rows(&accounts)?)
        {
            HeapTable::encode_row(&row, self.cfg.page_size)?;
        }
        let removed = previous
            .iter()
            .filter(|old| !accounts.iter().any(|a| a.user == old.user))
            .map(|a| a.user.clone())
            .collect();
        let op = WalOp::Accounts {
            accounts: accounts.clone(),
            removed,
            migrate_roles,
        };
        self.group_via_wal(std::slice::from_ref(&op))?;
        Ok(accounts)
    }

    /// 初始化并校验内置类型目录
    pub(super) fn bootstrap_types(&self, types: Vec<Row>) -> std::io::Result<Vec<Row>> {
        use std::io::Error;
        let _guard = self
            .write_lock
            .lock()
            .map_err(|_| Error::other("write lock poisoned"))?;
        if !self.account_table_ready()? {
            return Err(Error::other(
                "system catalog is not initialized; run csql-bootstrap",
            ));
        }
        require_superuser(&self.load_accounts()?)?;
        let columns = types_columns();
        let existing = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?
            .describe(TYPES_TABLE)
            .cloned();
        if existing
            .as_ref()
            .is_some_and(|s| !s.system || s.columns != columns)
        {
            return Err(Error::other("reserved type catalog collision"));
        }
        if existing.is_none()
            && (self.table_path(TYPES_TABLE).exists()
                || self.index_path(TYPES_TABLE, "id").exists())
        {
            return Err(Error::other("reserved type file collision"));
        }
        let mut rows = if existing.is_some() {
            self.with_existing_table(TYPES_TABLE, |t| t.scan())?
        } else {
            Vec::new()
        };
        let mut names = std::collections::HashSet::new();
        let mut ids = std::collections::HashSet::new();
        for row in &rows {
            let name = type_definition_name(row)?;
            let id = row
                .get("id")
                .and_then(serde_json::Value::as_i64)
                .ok_or_else(|| Error::other("invalid type id"))?;
            if id < 1 || !ids.insert(id) || !names.insert(name.to_string()) {
                return Err(Error::other("duplicate type catalog record"));
            }
        }
        let original = rows.clone();
        let mut requested = std::collections::HashSet::new();
        for mut definition in types {
            let name = type_definition_name(&definition)?.to_string();
            if definition.len() != 3 || !requested.insert(name.clone()) {
                return Err(Error::other("invalid or duplicate preinstalled type"));
            }
            if let Some(saved) = rows
                .iter()
                .find(|row| row.get("name").and_then(serde_json::Value::as_str) == Some(&name))
            {
                if saved.get("base_type") != definition.get("base_type")
                    || saved.get("parameterized") != definition.get("parameterized")
                {
                    return Err(Error::other(format!(
                        "preinstalled type definition conflict: {name}"
                    )));
                }
            } else {
                let id = rows
                    .iter()
                    .filter_map(|r| r.get("id").and_then(serde_json::Value::as_i64))
                    .max()
                    .unwrap_or(0)
                    .checked_add(1)
                    .ok_or_else(|| Error::other("type id exhausted"))?;
                definition.insert("id".into(), serde_json::json!(id));
                HeapTable::encode_row(&definition, self.cfg.page_size)?;
                rows.push(definition);
            }
        }
        if existing.is_some() && original == rows {
            return Ok(rows);
        }
        let mut ops = Vec::new();
        if existing.is_none() {
            ops.push(WalOp::CreateTable {
                table: TYPES_TABLE.into(),
                columns,
                object_id: None,
            });
        }
        ops.push(WalOp::ReplaceAll {
            table: TYPES_TABLE.into(),
            rows: rows.clone(),
        });
        self.recovery_required.store(true, Ordering::Release);
        self.group_via_wal(&ops)?;
        self.recovery_required.store(false, Ordering::Release);
        Ok(rows)
    }
}

/// 构造内置类型目录列定义
pub(super) fn types_columns() -> Vec<SchemaColumn> {
    vec![
        SchemaColumn {
            name: "id".into(),
            ty: "int".into(),
            nullable: false,
            primary_key: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "name".into(),
            ty: "varchar(64)".into(),
            nullable: false,
            unique: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "base_type".into(),
            ty: "varchar(64)".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "parameterized".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
    ]
}

/// 校验类型定义并读取名称
pub(super) fn type_definition_name(row: &Row) -> std::io::Result<&str> {
    let name = row
        .get("name")
        .and_then(serde_json::Value::as_str)
        .ok_or_else(|| std::io::Error::other("invalid type name"))?;
    let base = row
        .get("base_type")
        .and_then(serde_json::Value::as_str)
        .ok_or_else(|| std::io::Error::other("invalid type definition"))?;
    if name.is_empty()
        || name.len() > 48
        || !name
            .bytes()
            .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'_')
        || base.is_empty()
        || base.len() > 64
        || row
            .get("parameterized")
            .and_then(serde_json::Value::as_bool)
            .is_none()
    {
        return Err(std::io::Error::other("invalid type definition"));
    }
    Ok(name)
}

/// 账号列表转成行
pub(super) fn account_rows(accounts: &[Account]) -> std::io::Result<Vec<Row>> {
    accounts
        .iter()
        .map(|a| {
            Ok(HashMap::from([
                ("id".into(), serde_json::json!(a.id)),
                (
                    "password_hash".into(),
                    serde_json::Value::String(a.password_hash.clone()),
                ),
            ]))
        })
        .collect()
}

/// 身份元数据转成行
pub(super) fn identity_rows(accounts: &[Account]) -> std::io::Result<Vec<Row>> {
    accounts
        .iter()
        .map(|a| {
            Ok(HashMap::from([
                ("id".into(), serde_json::json!(a.id)),
                ("user".into(), serde_json::Value::String(a.user.clone())),
                ("can_login".into(), serde_json::json!(a.can_login)),
                ("is_superuser".into(), serde_json::json!(a.is_superuser)),
                (
                    "system_catalog_manager".into(),
                    serde_json::json!(a.system_catalog_manager),
                ),
                ("enabled".into(), serde_json::json!(a.enabled)),
                (
                    "identity_version".into(),
                    serde_json::json!(a.identity_version),
                ),
                (
                    "registered_at".into(),
                    serde_json::Value::String(a.registered_at.clone()),
                ),
                (
                    "last_login_at".into(),
                    match &a.last_login_at {
                        Some(stamp) => serde_json::Value::String(stamp.clone()),
                        None => serde_json::Value::Null,
                    },
                ),
                ("revision".into(), serde_json::json!(a.revision)),
            ]))
        })
        .collect()
}

/// 系统库的账号表结构：引导模块按这份定义建表
pub(super) fn users_columns() -> Vec<SchemaColumn> {
    vec![
        SchemaColumn {
            name: "id".into(),
            ty: "int".into(),
            nullable: false,
            auto_increment: true,
            primary_key: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "password_hash".into(),
            ty: "varchar(256)".into(),
            nullable: false,
            ..Default::default()
        },
    ]
}

/// 系统身份目录结构
pub(super) fn identity_columns() -> Vec<SchemaColumn> {
    vec![
        SchemaColumn {
            name: "id".into(),
            ty: "int".into(),
            nullable: false,
            primary_key: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "user".into(),
            ty: "varchar(64)".into(),
            nullable: false,
            unique: true,
            ..Default::default()
        },
        SchemaColumn {
            name: "can_login".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "is_superuser".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "system_catalog_manager".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "enabled".into(),
            ty: "bool".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "identity_version".into(),
            ty: "int".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "registered_at".into(),
            ty: "timestamp".into(),
            nullable: false,
            ..Default::default()
        },
        SchemaColumn {
            name: "last_login_at".into(),
            ty: "timestamp".into(),
            ..Default::default()
        },
        SchemaColumn {
            name: "revision".into(),
            ty: "int".into(),
            nullable: false,
            ..Default::default()
        },
    ]
}

/// 把系统表写进字典
pub(super) fn declare_system_schema(catalog: &mut Catalog, rows: &[Row]) -> std::io::Result<()> {
    catalog.rebuild_stats(USERS_TABLE, rows)?;
    catalog.set_columns(USERS_TABLE, users_columns())?;
    catalog.rebuild_stats(USERS_TABLE, rows)?;
    catalog.mark_system(USERS_TABLE)?;
    Ok(())
}

/// 读一行账号（兼容老格式）
fn decode_account_row(row: &Row) -> std::io::Result<Account> {
    if let Some(encoded) = row.get("account").and_then(serde_json::Value::as_str) {
        return serde_json::from_str(encoded)
            .map_err(|_| std::io::Error::other("invalid account record"));
    }
    let id = row
        .get("id")
        .and_then(serde_json::Value::as_i64)
        .ok_or_else(|| std::io::Error::other("invalid account record"))?;
    let user = row
        .get("user")
        .and_then(serde_json::Value::as_str)
        .ok_or_else(|| std::io::Error::other("invalid account record"))?;
    let password_hash = row
        .get("password_hash")
        .and_then(serde_json::Value::as_str)
        .ok_or_else(|| std::io::Error::other("invalid account record"))?;
    Ok(Account {
        id,
        user: user.to_string(),
        password_hash: password_hash.to_string(),
        revision: row
            .get("revision")
            .and_then(serde_json::Value::as_u64)
            .unwrap_or(1),
        registered_at: row
            .get("registered_at")
            .and_then(serde_json::Value::as_str)
            .unwrap_or("")
            .to_string(),
        last_login_at: row
            .get("last_login_at")
            .and_then(serde_json::Value::as_str)
            .map(str::to_string),
        can_login: row
            .get("can_login")
            .and_then(serde_json::Value::as_bool)
            .unwrap_or(true),
        is_superuser: row
            .get("is_superuser")
            .and_then(serde_json::Value::as_bool)
            .unwrap_or(false),
        system_catalog_manager: row
            .get("system_catalog_manager")
            .and_then(serde_json::Value::as_bool)
            .unwrap_or(false),
        enabled: row
            .get("enabled")
            .and_then(serde_json::Value::as_bool)
            .unwrap_or(true),
        identity_version: row
            .get("identity_version")
            .and_then(serde_json::Value::as_u64)
            .unwrap_or(0) as u8,
    })
}

/// 老记录没有注册时间就补当前时间
fn normalize_account(account: &mut Account) {
    if account.registered_at.is_empty() {
        account.registered_at = now_stamp();
    }
}

/// 当前 UTC 时间，写法与引擎的 timestamp 一致
fn now_stamp() -> String {
    let seconds = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs() as i64)
        .unwrap_or(0);
    format_timestamp(seconds)
}

/// Unix 秒转时间戳文本
fn format_timestamp(seconds: i64) -> String {
    let days = seconds.div_euclid(86_400);
    let rest = seconds.rem_euclid(86_400);
    let (year, month, day) = civil_from_days(days);
    format!(
        "{:04}-{:02}-{:02} {:02}:{:02}:{:02}",
        year,
        month,
        day,
        rest / 3600,
        (rest % 3600) / 60,
        rest % 60
    )
}

/// 天数 → (年, 月, 日)
fn civil_from_days(days: i64) -> (i64, u32, u32) {
    let z = days + 719_468;
    let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
    let doe = z - era * 146_097;
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let year = yoe + era * 400;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = (doy - (153 * mp + 2) / 5 + 1) as u32;
    let month = if mp < 10 { mp + 3 } else { mp - 9 } as u32;
    (if month <= 2 { year + 1 } else { year }, month, day)
}

/// 规范化并校验账号名
fn account_name(user: &str) -> std::io::Result<String> {
    if user.is_empty()
        || user.len() > 64
        || !user
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || b"_.-".contains(&c))
    {
        return Err(std::io::Error::other("invalid account name"));
    }
    Ok(user.to_ascii_lowercase())
}

/// 校验口令哈希长度，空串表示免密
fn validate_account_hash(hash: &str) -> std::io::Result<()> {
    if hash.len() > 256 {
        return Err(std::io::Error::other("invalid account credential"));
    }
    Ok(())
}

/// 造一条新账号记录
fn new_account(id: i64, user: &str, password_hash: String) -> std::io::Result<Account> {
    validate_account_hash(&password_hash)?;
    Ok(Account {
        id,
        user: account_name(user)?,
        password_hash,
        revision: 1,
        registered_at: now_stamp(),
        last_login_at: None,
        can_login: true,
        is_superuser: false,
        system_catalog_manager: false,
        enabled: true,
        identity_version: 1,
    })
}

/// 保留至少一个启用的登录管理员
pub(super) fn require_superuser(accounts: &[Account]) -> std::io::Result<()> {
    if accounts
        .iter()
        .any(|a| a.can_login && a.enabled && a.is_superuser)
    {
        Ok(())
    } else {
        Err(std::io::Error::other(
            "the last enabled login superuser cannot be removed",
        ))
    }
}
