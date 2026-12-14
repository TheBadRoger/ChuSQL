use super::maintenance::finish_system_publish;
use super::{Server, timestamp};
use crate::catalog::Catalog;
use crate::config::Config;
use crate::page_wal::sync_parent;
use crate::protocol::{Request, Response, blocked_table, reserved_table};
use std::collections::{HashMap, HashSet};
use std::path::PathBuf;
use std::sync::atomic::Ordering;
use std::sync::{Arc, Mutex};

// 管理具名库的目录和编号，按库路由请求并协调跨库访问。

/// 系统库名：账号表住在这里，其中的表都是系统表。服务启动时只建它一个，
/// 别的库一律要显式建（没有默认工作库）。
const SYSTEM_DATABASE: &str = "system";

/// 保留库：不能建、不能删。
fn reserved_database(name: &str) -> bool {
    name == SYSTEM_DATABASE
}

/// 每个库拥有独立的目录、字典、句柄和 WAL。
pub(super) struct Databases {
    root: Config,
    system: Arc<Server>,
    named: Mutex<HashMap<String, Arc<Server>>>,
}

impl Databases {
    /// 装载系统库与已有的具名库
    pub(super) fn new(cfg: Config) -> std::io::Result<Self> {
        finish_system_publish(&cfg.data_dir)?;
        let root = cfg.data_dir.join("databases");
        if root.is_symlink() {
            return Err(std::io::Error::other("invalid database root"));
        }
        std::fs::create_dir_all(&root)?;
        let canonical_root = std::fs::canonicalize(&root)?;
        if canonical_root.parent() != Some(std::fs::canonicalize(&cfg.data_dir)?.as_path()) {
            return Err(std::io::Error::other(
                "database root escapes data directory",
            ));
        }
        let mut directories = Vec::new();
        for entry in std::fs::read_dir(&root)? {
            let entry = entry?;
            let name = entry.file_name().to_string_lossy().to_string();
            if entry.file_type()?.is_dir() && temporary_database(&name) {
                std::fs::remove_dir_all(entry.path())?;
                sync_parent(&entry.path())?;
                continue;
            }
            if entry.file_type()?.is_dir()
                && valid_database(&name)
                && !reserved_database(&name)
                && name == name.to_ascii_lowercase()
            {
                if !entry.path().join("catalog.json").is_file() {
                    if entry.path().join("wal.log").try_exists()?
                        || entry.path().join("mvcc.json").try_exists()?
                    {
                        return Err(std::io::Error::other(format!(
                            "missing database catalog: {name}"
                        )));
                    }
                    continue;
                }
                if std::fs::canonicalize(entry.path())?.parent() != Some(canonical_root.as_path()) {
                    return Err(std::io::Error::other(
                        "database directory escapes database root",
                    ));
                }
                directories.push((name, entry.path()));
            }
        }
        let system_path = cfg.data_dir.join(SYSTEM_DATABASE);
        if !directories.is_empty() && !system_path.join("catalog.json").is_file() {
            return Err(std::io::Error::other(
                "missing system catalog, restore a backup",
            ));
        }
        let system = Arc::new(Self::open(&cfg, system_path)?);
        let mut named = HashMap::new();
        for (name, path) in directories {
            named.insert(name, Arc::new(Self::open(&cfg, path)?));
        }
        {
            let mut catalog = system
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
            let mut ids = HashSet::new();
            if catalog.database_id != 0 {
                ids.insert(catalog.database_id);
            }
            for server in named.values() {
                let id = server
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
                    .database_id;
                if id != 0 && !ids.insert(id) {
                    return Err(std::io::Error::other("duplicate database object id"));
                }
                catalog.object_high_water = catalog.object_high_water.max(id);
            }
            if catalog.database_id == 0 {
                catalog.database_id = catalog.reserve_object_id()?;
            }
            catalog.save(system.catalog_path())?;
        }
        let databases = Self {
            root: cfg,
            system,
            named: Mutex::new(named),
        };
        {
            let named = databases
                .named
                .lock()
                .map_err(|_| std::io::Error::other("database lock poisoned"))?;
            for server in named.values() {
                let mut catalog = server
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
                databases.assign_database_id(&mut catalog, server.catalog_path())?;
            }
        }
        Ok(databases)
    }

    /// 为数据库持久化不复用的编号
    fn assign_database_id(&self, catalog: &mut Catalog, path: PathBuf) -> std::io::Result<()> {
        if catalog.database_id == 0 {
            let mut system = self
                .system
                .catalog
                .lock()
                .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
            let id = system.reserve_object_id()?;
            system.save(self.system.catalog_path())?;
            catalog.database_id = id;
            catalog.object_high_water = catalog.object_high_water.max(id);
            catalog.save(path)?;
        }
        Ok(())
    }

    /// 统一恢复系统库和具名库
    pub(super) fn open(cfg: &Config, path: PathBuf) -> std::io::Result<Server> {
        let mut config = cfg.clone();
        config.data_dir = path;
        let server = Server::new(config)?;
        server.recover_wal()?;
        server.cleanup_generations()?;
        server.rebuild_stats()?;
        server.migrate_data()?;
        server.compact_tables()?;
        Ok(server)
    }

    /// 库级分发：先处理库管理，再转给选中的库
    pub(super) fn request(&self, mut value: serde_json::Value) -> std::io::Result<Response> {
        use std::io::Error;
        let method = value
            .get("method")
            .and_then(|v| v.as_str())
            .unwrap_or("")
            .to_string();
        if method == "validate_write" && value.get("schema_guard").is_none() {
            return Err(Error::other("write validation requires a schema guard"));
        }
        let guarded_write = if value.get("schema_guard").is_some() {
            match method.as_str() {
                "scan" | "schema_snapshot" | "scan_shard" | "lookup_by_index"
                | "range_by_index" | "validate_write" => false,
                "create_table" | "insert" | "insert_batch" | "delete_keys" | "replace_all"
                | "replace_schema" | "drop_column" | "drop_table" | "create_index"
                | "drop_index" => true,
                _ => {
                    return Err(Error::other(
                        "schema guard requires a supported table operation",
                    ));
                }
            }
        } else {
            false
        };
        let name = match value.get("database") {
            None => String::new(),
            Some(serde_json::Value::String(s)) => s.to_ascii_lowercase(),
            _ => return Err(Error::other("invalid database name")),
        };
        if !name.is_empty() && !valid_database(&name) {
            return Err(Error::other("invalid database name"));
        }
        let mut named = self
            .named
            .lock()
            .map_err(|_| Error::other("database lock poisoned"))?;
        match method.as_str() {
            "object_acl_read" => {
                drop(named);
                let _gate = self
                    .system
                    .gate
                    .read()
                    .map_err(|_| Error::other("database gate poisoned"))?;
                if self.system.recovery_required.load(Ordering::Acquire) {
                    return Err(Error::other("recovery required"));
                }
                return Ok(Response::Rows {
                    rows: self.system.object_acl_read()?,
                });
            }
            "object_acl_replace" => {
                drop(named);
                let _gate = self
                    .system
                    .gate
                    .write()
                    .map_err(|_| Error::other("database gate poisoned"))?;
                if self.system.recovery_required.load(Ordering::Acquire) {
                    return Err(Error::other("recovery required"));
                }
                let expected = match value.get("expected") {
                    None | Some(serde_json::Value::Null) => None,
                    Some(serde_json::Value::String(value)) => Some(value.as_str()),
                    _ => return Err(Error::other("invalid expected ACL payload")),
                };
                let payload = value
                    .get("payload")
                    .and_then(|value| value.as_str())
                    .ok_or_else(|| Error::other("missing ACL payload"))?;
                self.system.object_acl_replace(expected, payload)?;
                return Ok(Response::Ok);
            }
            "resolve_object" => {
                let server = if name == SYSTEM_DATABASE {
                    &self.system
                } else {
                    named
                        .get(&name)
                        .ok_or_else(|| Error::other("unknown database"))?
                };
                let _gate = server
                    .gate
                    .read()
                    .map_err(|_| Error::other("database gate poisoned"))?;
                if server.recovery_required.load(Ordering::Acquire) {
                    return Err(Error::other("recovery required"));
                }
                let catalog = server
                    .catalog
                    .lock()
                    .map_err(|_| Error::other("catalog lock poisoned"))?;
                let object_id = match value.get("table") {
                    None => None,
                    Some(serde_json::Value::String(table)) if !blocked_table(table) => {
                        let schema = catalog
                            .describe(table)
                            .ok_or_else(|| Error::other("unknown table"))?;
                        if schema.object_id == 0 {
                            return Err(Error::other("missing catalog object id"));
                        }
                        Some(schema.object_id)
                    }
                    _ => return Err(Error::other("invalid object table")),
                };
                return Ok(Response::Object {
                    database_id: catalog.database_id,
                    object_id,
                });
            }
            "all_catalogs" => {
                let servers: Vec<(String, Arc<Server>)> =
                    std::iter::once((SYSTEM_DATABASE.to_string(), Arc::clone(&self.system)))
                        .chain(
                            named
                                .iter()
                                .map(|(name, server)| (name.clone(), Arc::clone(server))),
                        )
                        .collect();
                drop(named);
                let mut schemas = Vec::new();
                for (database, server) in servers {
                    match server.handle_request(Request::ListCatalog) {
                        Response::Catalog { schemas: entries } => {
                            for mut entry in entries {
                                entry.table = format!("{database}.{}", entry.table);
                                schemas.push(entry);
                            }
                        }
                        other => return Ok(other),
                    }
                }
                return Ok(Response::Catalog { schemas });
            }
            "list_databases" => {
                let mut databases: Vec<String> = named.keys().cloned().collect();
                databases.sort();
                databases.push(SYSTEM_DATABASE.into());
                return Ok(Response::Tables { tables: databases });
            }
            "create_database" => {
                if !valid_database(&name) {
                    return Err(Error::other("invalid database name"));
                }
                if reserved_database(&name) || named.contains_key(&name) {
                    return Err(Error::other("database already exists"));
                }
                let root = self.root.data_dir.join("databases");
                let target = root.join(&name);
                if target.try_exists()? || target.is_symlink() {
                    return Err(Error::other("database directory already exists"));
                }
                let staged = root.join(format!(".creating-{name}-{}", timestamp()?));
                std::fs::create_dir(&staged)?;
                let mut catalog = Catalog::default();
                self.assign_database_id(&mut catalog, staged.join("catalog.json"))?;
                let mut cfg = self.root.clone();
                cfg.data_dir = target.clone();
                let server = Arc::new(Server::from_catalog(cfg, catalog)?);
                std::fs::rename(&staged, &target)?;
                named.insert(name, server);
                sync_parent(&target)?;
                return Ok(Response::Ok);
            }
            "drop_database" => {
                if name == SYSTEM_DATABASE {
                    return Err(Error::other("cannot drop the system database"));
                }
                let server = named
                    .get(&name)
                    .ok_or_else(|| Error::other("unknown database"))?;
                if Arc::strong_count(server) != 1 {
                    return Err(Error::other("database is in use"));
                }
                let root = std::fs::canonicalize(self.root.data_dir.join("databases"))?;
                let target = std::fs::canonicalize(&server.cfg.data_dir)?;
                if target != root.join(&name)
                    || server.cfg.data_dir.is_symlink()
                    || !target.join("catalog.json").is_file()
                {
                    return Err(Error::other("invalid database directory"));
                }
                let tombstone = root.join(format!(".dropped-{name}-{}", timestamp()?));
                std::fs::rename(&target, &tombstone)?;
                named.remove(&name);
                sync_parent(&tombstone)?;
                std::fs::remove_dir_all(&tombstone).map_err(|e| {
                    Error::other(format!("database dropped; directory cleanup failed: {e}"))
                })?;
                sync_parent(&tombstone)?;
                return Ok(Response::Ok);
            }
            "use_database" => {
                return if reserved_database(&name) || named.contains_key(&name) {
                    Ok(Response::Ok)
                } else {
                    Err(Error::other("unknown database"))
                };
            }
            _ => {}
        }
        let mut selected = name;
        let qualified = value
            .get("table")
            .and_then(|v| v.as_str())
            .map(str::to_owned);
        if let Some((database, table)) = qualified.as_deref().and_then(|t| t.split_once('.')) {
            if !valid_database(database) {
                return Err(Error::other("invalid database name"));
            }
            selected = database.to_ascii_lowercase();
            value["table"] = serde_json::Value::String(table.to_string());
        }
        let guard: Option<Vec<crate::protocol::BoundSchema>> = value
            .get("schema_guard")
            .map(|guard| serde_json::from_value(guard.clone()).map_err(Error::other))
            .transpose()?;
        let request: Request = serde_json::from_value(value).map_err(Error::other)?;
        let global = matches!(
            request,
            Request::AccountsList
                | Request::CatalogManage { .. }
                | Request::AccountCreate { .. }
                | Request::IdentityInitialize { .. }
                | Request::RoleCreate { .. }
                | Request::IdentityAlter { .. }
                | Request::AccountReset { .. }
                | Request::AccountLogin { .. }
                | Request::AccountDrop { .. }
                | Request::BootstrapSystem { .. }
                | Request::BootstrapTypes { .. }
                | Request::SystemStatus
                | Request::Ping
        );
        if !global && selected.is_empty() {
            return Err(Error::other("no database selected"));
        }
        let server = if global || selected == SYSTEM_DATABASE {
            Arc::clone(&self.system)
        } else {
            Arc::clone(
                named
                    .get(&selected)
                    .ok_or_else(|| Error::other("unknown database"))?,
            )
        };
        if let Some(bindings) = guard {
            let mut servers =
                std::collections::BTreeMap::from([(selected.clone(), Arc::clone(&server))]);
            let mut dependencies = Vec::new();
            for binding in bindings {
                let (database, table) = binding
                    .table
                    .split_once('.')
                    .unwrap_or((&selected, &binding.table));
                let database = database.to_ascii_lowercase();
                if !valid_database(&database) {
                    return Err(Error::other("invalid bound database name"));
                }
                let dependency = if database == SYSTEM_DATABASE {
                    Arc::clone(&self.system)
                } else {
                    Arc::clone(
                        named
                            .get(&database)
                            .ok_or_else(|| Error::other("bound query database changed"))?,
                    )
                };
                servers.insert(database.clone(), dependency);
                dependencies.push((database, table.to_owned(), binding));
            }
            let creation = matches!(&request, Request::CreateTable { columns, .. }
            if !dependencies.is_empty() && dependencies.iter().all(|(database, table, _)| {
                database == &selected && (table.starts_with("__system_domain_")
                    || columns.iter().any(|c| c.references.as_ref().is_some_and(|(parent, _, _)| parent == table)))
            }));
            if !creation
                && !dependencies.iter().any(|(database, table, _)| {
                    database == &selected && Some(table.as_str()) == request.table()
                })
            {
                return Err(Error::other("bound table operation has no schema guard"));
            }
            drop(named);
            // 全部库按名称取门；写入目标独占，其他依赖共享。
            let _gates = servers
                .iter()
                .map(|(database, server)| {
                    if guarded_write && database == &selected {
                        server
                            .gate
                            .write()
                            .map(|gate| (None, Some(gate)))
                            .map_err(|_| Error::other("storage write gate poisoned"))
                    } else {
                        server
                            .gate
                            .read()
                            .map(|gate| (Some(gate), None))
                            .map_err(|_| Error::other("storage read gate poisoned"))
                    }
                })
                .collect::<std::io::Result<Vec<_>>>()?;
            for (database, table, binding) in &dependencies {
                servers[database].validate_bound_schema(table, binding)?;
            }
            return Ok(Response::Guarded {
                response: Box::new(server.dispatch(request)),
            });
        }
        drop(named);
        Ok(server.handle_request(request))
    }
}

/// 读取守卫中的精确十进制编号
pub(super) fn parse_bound_number(value: &str) -> std::io::Result<u64> {
    if value.is_empty() || value.len() > 20 || !value.bytes().all(|c| c.is_ascii_digit()) {
        return Err(std::io::Error::other("invalid bound catalog number"));
    }
    value.parse().map_err(std::io::Error::other)
}

/// 只清理符合库名和时间标记规则的暂存目录
fn temporary_database(name: &str) -> bool {
    name.strip_prefix(".creating-")
        .or_else(|| name.strip_prefix(".dropped-"))
        .and_then(|suffix| suffix.rsplit_once('-'))
        .is_some_and(|(db, stamp)| {
            valid_database(db)
                && !reserved_database(db)
                && db == db.to_ascii_lowercase()
                && stamp.len() >= 19
                && stamp.bytes().all(|b| b.is_ascii_digit())
                && stamp.parse::<u128>().is_ok()
        })
}

/// 校验库名是否合法
fn valid_database(name: &str) -> bool {
    let lower = name.to_ascii_lowercase();
    let device = matches!(lower.as_str(), "con" | "prn" | "aux" | "nul")
        || (lower.len() == 4
            && (lower.starts_with("com") || lower.starts_with("lpt"))
            && lower.as_bytes()[3].is_ascii_digit());
    !name.is_empty()
        && name.len() <= 64
        && !device
        && !reserved_table(name)
        && name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_')
        && name
            .as_bytes()
            .first()
            .is_some_and(|c| c.is_ascii_alphabetic() || *c == b'_')
}
