use std::sync::Arc;

use chusql_core_storage::runtime::Storage;

// 共享真实存储句柄和临时目录。释放最后一个句柄后才能重开同一个库。

mod accounts;
mod catalog;
mod databases;
mod guards;
mod indexes;
mod migration;
mod recovery;
mod scan;
mod system;
mod types;
mod writes;

/// 发一条请求并断言状态是 ok
fn request_ok(c: &Storage, value: serde_json::Value) -> Result<(), Box<dyn std::error::Error>> {
    let response: serde_json::Value = serde_json::from_str(&send(c, &value.to_string()))?;
    assert_eq!(response["status"], "ok", "{value}: {response}");
    Ok(())
}

/// 创建使用独立目录的测试库
fn start_server() -> (Arc<Storage>, tempfile::TempDir) {
    let data = tempfile::tempdir().unwrap();
    (start_server_in(data.path()), data)
}

/// 在已有目录重开并引导测试库
fn start_server_in(data: &std::path::Path) -> Arc<Storage> {
    let storage = open_storage(&write_config(data));
    bootstrap(&storage);
    storage
}

/// 装载配置，保留未初始化的系统库
fn open_storage(config: &std::path::Path) -> Arc<Storage> {
    Arc::new(Storage::open(config.to_str()).expect("open storage"))
}

/// 生成只写数据目录的临时配置文件
fn write_config(data: &std::path::Path) -> std::path::PathBuf {
    let id = std::process::id();
    let ns = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let path = data.join(format!("chusql-{}-{}.toml", id, ns));
    let text = format!("[storage]\ndata_dir = '{}'\n", data.display());
    std::fs::write(&path, text).unwrap();
    path
}

/// 测试用的库名：system 之外的库由测试自建
const FIXTURE_DATABASE: &str = "main";

/// 请求没写库名时补上测试库
fn with_default_database(line: &str) -> String {
    match serde_json::from_str::<serde_json::Value>(line) {
        Ok(serde_json::Value::Object(mut object)) => {
            object
                .entry("database")
                .or_insert_with(|| serde_json::Value::String(FIXTURE_DATABASE.to_string()));
            serde_json::Value::Object(object).to_string()
        }
        _ => line.to_string(),
    }
}

/// 引导系统目录并在首次打开时建测试库
fn bootstrap(storage: &Storage) {
    let reply = send_raw(storage, r#"{"method":"bootstrap_system"}"#);
    assert!(reply.contains(r#""status":"system""#), "{reply}");
    let reply = send_raw(
        storage,
        &format!(r#"{{"method":"create_database","database":"{FIXTURE_DATABASE}"}}"#),
    );
    assert!(
        reply.contains(r#""status":"ok""#) || reply.contains("database already exists"),
        "{reply}"
    );
}

/// 发一行请求读一行响应（没写库名就补测试库）
fn send(c: &Storage, line: &str) -> String {
    send_raw(c, &with_default_database(line))
}

/// 原样发一行请求，不补库名——用来验证"没选库"的行为
fn send_raw(c: &Storage, line: &str) -> String {
    c.request_line(line).trim().to_string()
}

/// 生成两项预装类型定义
fn type_seed_request() -> serde_json::Value {
    serde_json::json!({"method":"bootstrap_types","types":[
        {"name":"int","base_type":"int","parameterized":false},
        {"name":"text","base_type":"str","parameterized":false}
    ]})
}

/// 从目录读取当前物理堆路径
fn active_heap(
    data: &std::path::Path,
    table: &str,
) -> Result<std::path::PathBuf, Box<dyn std::error::Error>> {
    let directory = data.join("databases/main");
    let catalog = chusql_core_storage::catalog::Catalog::load(directory.join("catalog.json"))?;
    let generation = &catalog
        .describe(table)
        .ok_or("test table missing")?
        .file_generation;
    Ok(directory.join(if generation.is_empty() {
        format!("{table}.db")
    } else {
        format!("{table}.g{generation}.db")
    }))
}
