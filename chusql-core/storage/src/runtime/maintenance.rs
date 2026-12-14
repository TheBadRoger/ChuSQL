use super::accounts::{
    identity_columns, require_superuser, type_definition_name, types_columns, users_columns,
};
use super::{Server, Storage, lock_data_directory, timestamp};
use crate::catalog::Catalog;
use crate::config::{self, Config};
use crate::page_wal::sync_parent;
use crate::protocol::{IDENTITIES_TABLE, Request, Row, SchemaColumn, TYPES_TABLE, USERS_TABLE};
use crate::wal::{committed_ops, records_after};

// 离线校验和修复系统库，恢复被中断的目录切换。

/// 完成已确认的系统库切换，保留原库备份
pub(super) fn finish_system_publish(root: &std::path::Path) -> std::io::Result<()> {
    use std::io::Error;
    let marker = root.join(".system-publish");
    if marker.is_symlink() {
        return Err(Error::other("invalid system publication marker"));
    }
    if !marker.try_exists()? {
        return Ok(());
    }
    let (stamp, original): (u128, bool) = serde_json::from_slice(&std::fs::read(&marker)?)?;
    let system = root.join("system");
    let backup = root.join(format!("system-backup-{stamp}"));
    let work = root.join(format!("bootstrap-work-{stamp}"));
    let staged = work.join("system");
    for path in [&system, &backup, &work, &staged] {
        if path.is_symlink() || (path.try_exists()? && !path.is_dir()) {
            return Err(Error::other("invalid system publication directory"));
        }
    }
    if staged.try_exists()? {
        let catalog = staged.join("catalog.json");
        if !catalog.is_file() || Catalog::load(catalog)?.all_tables().is_empty() {
            return Err(Error::other("missing staged system catalog"));
        }
        match (original, system.try_exists()?, backup.try_exists()?) {
            (true, true, false) => {
                std::fs::rename(&system, &backup)?;
                sync_parent(&backup)?;
            }
            (true, false, true) | (false, false, false) => {}
            _ => return Err(Error::other("ambiguous system publication state")),
        }
        std::fs::rename(&staged, &system)?;
        sync_parent(&system)?;
        sync_parent(&staged)?;
    }
    if !system.join("catalog.json").is_file() || backup.try_exists()? != original {
        return Err(Error::other("incomplete system publication"));
    }
    std::fs::remove_file(&marker)?;
    sync_parent(&marker)
}

/// 复制系统目录并拒绝链接文件
fn copy_system_directory(
    source: &std::path::Path,
    target: &std::path::Path,
) -> std::io::Result<()> {
    std::fs::create_dir_all(target)?;
    for entry in std::fs::read_dir(source)? {
        let entry = entry?;
        let ty = entry.file_type()?;
        if ty.is_symlink() {
            return Err(std::io::Error::other(
                "system directory contains a symbolic link",
            ));
        }
        if ty.is_dir() {
            copy_system_directory(&entry.path(), &target.join(entry.file_name()))?;
        } else if ty.is_file() {
            let path = target.join(entry.file_name());
            std::fs::copy(entry.path(), &path)?;
            std::fs::File::open(path)?.sync_all()?;
        } else {
            return Err(std::io::Error::other("unsupported system directory entry"));
        }
    }
    sync_parent(&target.join("catalog.json"))
}

/// 构造可重建的系统表结构
fn maintenance_schemas() -> Vec<(&'static str, Vec<SchemaColumn>)> {
    let text = |name: &str, size: usize| SchemaColumn {
        name: name.into(),
        ty: format!("varchar({size})"),
        ..Default::default()
    };
    vec![
        (USERS_TABLE, users_columns()),
        (IDENTITIES_TABLE, identity_columns()),
        (TYPES_TABLE, types_columns()),
        ("__system_roles", vec![text("name", 64)]),
        (
            "__system_grants",
            vec![text("role", 64), text("privilege", 16), text("object", 128)],
        ),
        (
            "__system_grant_options",
            vec![text("role", 64), text("privilege", 16), text("object", 128)],
        ),
        (
            "__system_members",
            vec![text("role", 64), text("member", 64)],
        ),
    ]
}

/// 验证隔离副本并执行所选恢复策略
fn maintenance_candidate(
    cfg: Config,
    mode: &str,
    user: &str,
    hash: &str,
    types: Vec<Row>,
) -> Result<(), String> {
    if mode == "reset" {
        let seed = Server::new(cfg.clone()).map_err(|e| e.to_string())?;
        seed.bootstrap_system(Some(user), Some(hash))
            .map_err(|e| e.to_string())?;
        seed.bootstrap_types(types.clone())
            .map_err(|e| e.to_string())?;
    }
    let repair = mode == "repair";
    let catalog_path = cfg.data_dir.join("catalog.json");
    let mut schemas = maintenance_schemas();
    if cfg.data_dir.join("__system_object_acl.db").is_file() {
        schemas.push((
            "__system_object_acl",
            vec![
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
        ));
    }
    let mut missing_data = Vec::new();
    let mut catalog = match Catalog::load(&catalog_path) {
        Ok(catalog) if !catalog.all_tables().is_empty() => catalog,
        Ok(catalog)
            if std::fs::read_dir(&cfg.data_dir)
                .map_err(|e| e.to_string())?
                .next()
                .is_none() =>
        {
            catalog
        }
        _ if mode == "recover" && !catalog_path.with_extension("recovery.pending").exists() => {
            let mirror = Catalog::load(catalog_path.with_extension("recovery"))
                .map_err(|e| e.to_string())?;
            if mirror.all_tables().is_empty() {
                return Err(
                    "cannot reconstruct system object IDs without a trusted catalog backup".into(),
                );
            }
            mirror
        }
        Err(error) => return Err(error.to_string()),
        _ => return Err("missing or incomplete system catalog".into()),
    };
    for (name, columns) in &schemas {
        let file = cfg.data_dir.join(format!("{name}.db"));
        if let Some(schema) = catalog
            .describe(name)
            .filter(|s| !file.exists() && s.row_count > 0)
        {
            missing_data.push((*name, schema.row_count));
        }
        if repair && !file.exists() && catalog.describe(name).is_none_or(|s| s.row_count != 0) {
            return Err(format!(
                "repair would require initializing or recovering data in {name}"
            ));
        }
        if catalog.describe(name).is_none() {
            catalog
                .create_table(name, columns.clone())
                .map_err(|e| e.to_string())?;
        } else {
            catalog
                .set_columns(name, columns.clone())
                .map_err(|e| e.to_string())?;
        }
        catalog.mark_system(name).map_err(|e| e.to_string())?;
    }
    catalog.save(&catalog_path).map_err(|e| e.to_string())?;
    let server = Server::new(cfg).map_err(|e| e.to_string())?;
    if repair {
        let scan = server.wal.read_all().map_err(|e| e.to_string())?;
        let checkpoint = server
            .wal
            .read_checkpoint()
            .map_err(|e| e.to_string())?
            .unwrap_or(0);
        if !committed_ops(&records_after(&scan.records, checkpoint)).is_empty() {
            return Err("repair would require replaying WAL data".into());
        }
    } else {
        server.recover_wal().map_err(|e| e.to_string())?;
    }
    for (name, _) in &schemas {
        server
            .with_table(name, |t| t.flush())
            .map_err(|e| e.to_string())?;
    }
    if !repair {
        if mode == "recover"
            && server
                .load_accounts()
                .map_err(|e| e.to_string())?
                .is_empty()
            && hash.is_empty()
        {
            return Err(
                "recover requires --password-stdin to initialize a missing administrator".into(),
            );
        }
        server
            .bootstrap_system(Some(user), Some(hash))
            .map_err(|e| e.to_string())?;
        server
            .accounts_request(Request::IdentityInitialize {
                administrator: user.into(),
            })
            .map_err(|e| e.to_string())?;
        server
            .bootstrap_types(types.clone())
            .map_err(|e| e.to_string())?;
    }
    let accounts = server.load_accounts().map_err(|e| e.to_string())?;
    require_superuser(&accounts).map_err(|e| e.to_string())?;
    for (name, expected) in missing_data {
        let rows = server
            .with_existing_table(name, |t| t.scan())
            .map_err(|e| e.to_string())?;
        if (rows.len() as u64) < expected {
            return Err(format!(
                "WAL cannot reconstruct all missing data in {name}; restore a backup or use reset"
            ));
        }
    }
    if repair {
        let saved = server
            .with_existing_table(TYPES_TABLE, |t| t.scan())
            .map_err(|e| e.to_string())?;
        if types.iter().any(|wanted| {
            !saved.iter().any(|row| {
                wanted
                    .iter()
                    .all(|(key, value)| row.get(key) == Some(value))
            })
        }) {
            return Err("repair would require changing preinstalled type data".into());
        }
    }
    for (name, _) in &schemas {
        server
            .with_existing_table(name, |t| t.scan())
            .map_err(|e| e.to_string())?;
    }
    {
        let mut catalog = server.catalog.lock().map_err(|_| "catalog lock poisoned")?;
        catalog.identity_high_water = catalog
            .identity_high_water
            .max(accounts.iter().map(|a| a.id).max().unwrap_or(0));
        catalog
            .save(server.catalog_path())
            .map_err(|e| e.to_string())?;
    }
    server.rebuild_stats().map_err(|e| e.to_string())?;
    server.flush_all_tables().map_err(|e| e.to_string())?;
    Ok(())
}

impl Storage {
    /// 离线修复或重建系统目录
    pub fn maintenance(config_path: Option<&str>, request: &str) -> Result<String, String> {
        let loaded = config::load(config_path)?;
        let cfg = loaded.config;
        let _lock = lock_data_directory(&cfg).map_err(|e| e.to_string())?;
        finish_system_publish(&cfg.data_dir).map_err(|e| e.to_string())?;
        let input: serde_json::Value = serde_json::from_str(request).map_err(|e| e.to_string())?;
        let mode = input
            .get("mode")
            .and_then(|v| v.as_str())
            .ok_or("missing maintenance mode")?;
        if !["repair", "recover", "reset"].contains(&mode) {
            return Err("invalid maintenance mode".into());
        }
        let user = input.get("user").and_then(|v| v.as_str()).unwrap_or("root");
        let hash = input
            .get("password_hash")
            .and_then(|v| v.as_str())
            .unwrap_or("");
        let types: Vec<Row> =
            serde_json::from_value(input.get("types").cloned().ok_or("missing type manifest")?)
                .map_err(|e| e.to_string())?;
        if types.is_empty() {
            return Err("type manifest must not be empty".into());
        }
        for row in &types {
            type_definition_name(row).map_err(|e| e.to_string())?;
        }
        let stamp = timestamp().map_err(|e| e.to_string())?;
        let system = cfg.data_dir.join("system");
        if system.is_symlink() {
            return Err("system directory cannot be a symbolic link".into());
        }
        let work = cfg.data_dir.join(format!("bootstrap-work-{stamp}"));
        let backup = cfg.data_dir.join(format!("system-backup-{stamp}"));
        let staged = work.join("system");
        std::fs::create_dir(&work).map_err(|e| e.to_string())?;
        std::fs::create_dir(&staged).map_err(|e| e.to_string())?;
        if mode != "reset" && system.exists() {
            copy_system_directory(&system, &staged).map_err(|e| e.to_string())?;
        }
        let mut candidate_cfg = cfg.clone();
        candidate_cfg.data_dir = staged.clone();
        let result = maintenance_candidate(candidate_cfg, mode, user, hash, types);
        if let Err(err) = result {
            return Err(format!(
                "{err}; original system directory was not changed; candidate: {}. Try csql-bootstrap recover or reset",
                work.display()
            ));
        }
        if mode == "repair" && system.exists() {
            for entry in std::fs::read_dir(&system).map_err(|e| e.to_string())? {
                let entry = entry.map_err(|e| e.to_string())?;
                if entry.path().extension().and_then(|s| s.to_str()) == Some("db")
                    && std::fs::read(entry.path()).map_err(|e| e.to_string())?
                        != std::fs::read(staged.join(entry.file_name()))
                            .map_err(|e| e.to_string())?
                {
                    return Err("repair would modify table data; original system directory was not changed. Use recover or reset".into());
                }
            }
        }
        let marker = cfg.data_dir.join(".system-publish");
        let pending = work.join("publish.pending");
        // 同步候选与发布意图后才允许移动原库。
        let publish = || -> std::io::Result<()> {
            sync_parent(&staged.join("catalog.json"))?;
            sync_parent(&staged)?;
            sync_parent(&work)?;
            let file = std::fs::File::create_new(&pending)?;
            serde_json::to_writer(&file, &(stamp, system.try_exists()?))?;
            file.sync_all()?;
            drop(file);
            std::fs::rename(&pending, &marker)?;
            sync_parent(&marker)?;
            finish_system_publish(&cfg.data_dir)
        };
        publish().map_err(|e| {
            format!(
                "system publication failed: {e}, candidate: {}",
                work.display()
            )
        })?;
        serde_json::to_string(&serde_json::json!({"status":"maintenance", "mode":mode, "backup":backup, "candidate":work,
            "message":"System maintenance completed. Business databases were preserved."})).map_err(|e| e.to_string())
    }
}
