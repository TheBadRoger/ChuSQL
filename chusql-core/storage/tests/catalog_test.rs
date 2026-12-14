use chusql_core_storage::catalog::Catalog;
use chusql_core_storage::protocol::Row;
use serde_json::json;

// 数据字典测试：补列、去重、未知表。

/// 已分配库编号后不能从存活对象猜测编号上限
#[test]
fn missing_high_water_marks_fail_closed() -> std::io::Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("catalog.json");
    let mut catalog = Catalog::default();
    catalog.database_id = catalog.reserve_object_id()?;
    catalog.create_table("removed", vec![])?;
    catalog.drop_table("removed")?;
    for key in ["object_high_water", "identity_high_water"] {
        let mut saved = json!(catalog);
        saved.as_object_mut().unwrap().remove(key);
        let bytes = serde_json::to_vec(&saved)?;
        std::fs::write(&path, &bytes)?;
        assert!(
            Catalog::load(&path)
                .unwrap_err()
                .to_string()
                .contains("high water")
        );
        assert_eq!(std::fs::read(&path)?, bytes);
    }
    Ok(())
}

/// 结构变化递增版本，数据及重复应用不变
#[test]
fn schema_versions_track_structure_and_survive_reload() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");
    let mut c = Catalog::default();
    c.create_table("t", vec![]).unwrap();
    assert_eq!(c.describe("t").unwrap().schema_version, 1);
    let values = row(&[("id", json!(1)), ("name", json!("a"))]);
    c.record_insert("t", &values).unwrap();
    assert_eq!(c.describe("t").unwrap().schema_version, 2);
    c.rebuild_stats("t", &[values]).unwrap();
    let columns = c.describe("t").unwrap().columns.clone();
    c.set_columns("t", columns).unwrap();
    assert_eq!(c.describe("t").unwrap().schema_version, 2);
    c.remove_column("t", "name").unwrap();
    c.remove_column("t", "name").unwrap();
    assert_eq!(c.describe("t").unwrap().schema_version, 3);
    c.rename_table("t", "renamed").unwrap();
    c.save(&path).unwrap();
    let c = Catalog::load(&path).unwrap();
    assert_eq!(c.describe("renamed").unwrap().schema_version, 4);
}

/// 旧目录版本未知，首个结构变更才递增
#[test]
fn legacy_schema_version_remains_unknown_until_change() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");
    std::fs::write(
        &path,
        json!({"tables": {
            "t": {"object_id": 42, "columns": []}
        }})
        .to_string(),
    )
    .unwrap();
    let mut c = Catalog::load(&path).unwrap();
    assert_eq!(c.describe("t").unwrap().schema_version, 0);
    c.save(&path).unwrap();
    c = Catalog::load(&path).unwrap();
    assert_eq!(c.describe("t").unwrap().schema_version, 0);
    c.ensure_columns("t", &row(&[("id", json!(1))])).unwrap();
    assert_eq!(c.describe("t").unwrap().schema_version, 1);
    assert_eq!(c.describe("t").unwrap().object_id, 42);
}

/// 版本耗尽拒绝结构变更并保留原定义
#[test]
fn exhausted_schema_version_preserves_structure() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");
    std::fs::write(
        &path,
        json!({"tables": {
            "t": {"object_id": 42, "schema_version": u64::MAX,
                "columns": [{"name": "id", "ty": "int"}]}
        }})
        .to_string(),
    )
    .unwrap();
    let mut c = Catalog::load(&path).unwrap();
    assert!(c.remove_column("t", "id").is_err());
    assert!(c.set_columns("t", vec![]).is_err());
    assert!(c.rename_table("t", "other").is_err());
    assert!(c.ensure_columns("t", &row(&[("new", json!(1))])).is_err());
    assert_eq!(c.describe("t").unwrap().columns.len(), 1);
    assert_eq!(c.describe("t").unwrap().schema_version, u64::MAX);
    assert!(c.describe("other").is_none());
    c.record_insert("t", &row(&[("id", json!(1))])).unwrap();
}

/// 表删除重建和重载均保留编号规则
#[test]
fn object_ids_survive_reload_and_are_not_reused() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");
    let mut catalog = Catalog::default();
    catalog.create_table("t", vec![]).unwrap();
    let old = catalog.describe("t").unwrap().object_id;
    assert_ne!(old, 0);
    catalog.save(&path).unwrap();
    let mut catalog = Catalog::load(&path).unwrap();
    assert_eq!(catalog.describe("t").unwrap().object_id, old);
    catalog.drop_table("t").unwrap();
    catalog.save(&path).unwrap();
    let mut catalog = Catalog::load(&path).unwrap();
    catalog.create_table("t", vec![]).unwrap();
    assert!(catalog.describe("t").unwrap().object_id > old);
}

/// 旧目录迁移保留已有编号并拒绝重复
#[test]
fn legacy_object_ids_upgrade_without_collisions() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");
    std::fs::write(
        &path,
        json!({"tables": {
            "a": {"columns": [], "object_id": 42},
            "b": {"columns": []}
        }})
        .to_string(),
    )
    .unwrap();
    let catalog = Catalog::load(&path).unwrap();
    assert_eq!(catalog.describe("a").unwrap().object_id, 42);
    assert_eq!(catalog.describe("b").unwrap().object_id, 43);
    catalog.save(&path).unwrap();
    assert_eq!(
        Catalog::load(&path)
            .unwrap()
            .describe("b")
            .unwrap()
            .object_id,
        43
    );
    std::fs::write(
        &path,
        json!({"tables": {
            "a": {"columns": [], "object_id": 42},
            "b": {"columns": [], "object_id": 42}
        }})
        .to_string(),
    )
    .unwrap();
    assert!(
        Catalog::load(&path)
            .unwrap_err()
            .to_string()
            .contains("duplicate")
    );
}

/// 编号耗尽明确失败且不建立对象
#[test]
fn exhausted_object_ids_fail_without_creating_table() {
    let mut catalog = Catalog::default();
    catalog.object_high_water = u64::MAX;
    assert!(catalog.create_table("t", vec![]).is_err());
    assert!(catalog.describe("t").is_none());
}

/// 用键值对构造一行
fn row(pairs: &[(&str, serde_json::Value)]) -> Row {
    let mut m = Row::new();
    for (k, v) in pairs {
        m.insert((*k).to_string(), v.clone());
    }
    m
}

/// 空文件得到空字典，未知表返回 None
#[test]
fn empty_file_gives_empty_catalog_and_unknown_table_returns_none() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");
    let c = Catalog::load(&path).unwrap();
    assert_eq!(c.table_names().len(), 0);
    assert!(c.describe("nope").is_none());
}

/// 补列之后能查到 schema
#[test]
fn ensure_then_describe() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");

    let mut c = Catalog::load(&path).unwrap();
    c.ensure_columns("users", &row(&[("id", json!(1)), ("name", json!("Alice"))]))
        .unwrap();
    c.save(&path).unwrap();

    let c2 = Catalog::load(&path).unwrap();
    let s = c2.describe("users").unwrap();
    assert_eq!(s.columns.len(), 2);
    let names: Vec<&str> = s.columns.iter().map(|c| c.name.as_str()).collect();
    assert!(names.contains(&"id"));
    assert!(names.contains(&"name"));
    let id_col = s.columns.iter().find(|c| c.name == "id").unwrap();
    assert_eq!(id_col.ty, "int");
    let name_col = s.columns.iter().find(|c| c.name == "name").unwrap();
    assert_eq!(name_col.ty, "str");
}

/// 再插入不会重复列
#[test]
fn second_insert_does_not_duplicate_columns() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");

    let mut c = Catalog::load(&path).unwrap();
    c.ensure_columns("users", &row(&[("id", json!(1))]))
        .unwrap();
    c.ensure_columns("users", &row(&[("id", json!(2))]))
        .unwrap();
    assert_eq!(c.describe("users").unwrap().columns.len(), 1);
}

/// 删列同时清掉统计与索引
#[test]
fn remove_column_drops_definition_stats_and_index() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");

    let mut c = Catalog::load(&path).unwrap();
    c.ensure_columns("t", &row(&[("id", json!(1)), ("code", json!(5))]))
        .unwrap();
    c.add_index("t", "code").unwrap();
    c.rebuild_stats("t", &[row(&[("id", json!(1)), ("code", json!(5))])])
        .unwrap();

    let removed = c.remove_column("t", "code").unwrap();
    assert!(removed, "first remove should hit the column");
    let s = c.describe("t").unwrap();
    assert_eq!(s.columns.len(), 1);
    assert_eq!(s.columns[0].name, "id");
    assert!(s.indexes.is_empty(), "index on code should be gone");
    assert!(
        !s.stats.contains_key("code"),
        "stats for code should be gone"
    );

    let again = c.remove_column("t", "code").unwrap();
    assert!(!again);

    assert!(c.remove_column("nope", "code").is_err());
}

/// 直方图随插入累计、随删除递减，值跑出区间就拓宽
#[test]
fn stats_track_a_histogram_for_numeric_columns() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");

    let mut c = Catalog::load(&path).unwrap();
    let rows: Vec<Row> = (0..100)
        .map(|n| row(&[("id", json!(n)), ("name", json!(format!("u{}", n)))]))
        .collect();
    c.rebuild_stats("t", &rows).unwrap();

    let s = c.describe("t").unwrap();
    let id = s.stats.get("id").unwrap();
    assert_eq!(id.distinct, 100);
    assert_eq!(id.lo, Some(0.0));
    assert_eq!(id.hi, Some(99.0));
    assert_eq!(id.hist.len(), 16);
    assert_eq!(id.hist.iter().sum::<u64>(), 100);
    let name = s.stats.get("name").unwrap();
    assert!(name.hist.is_empty(), "字符串列不进直方图");
    assert_eq!(name.lo, None);

    c.record_insert("t", &row(&[("id", json!(1000)), ("name", json!("x"))]))
        .unwrap();
    let s = c.describe("t").unwrap();
    let id = s.stats.get("id").unwrap();
    assert_eq!(id.lo, Some(0.0));
    assert_eq!(id.hi, Some(1000.0));
    assert_eq!(id.hist.iter().sum::<u64>(), 101);

    c.record_delete("t", &[row(&[("id", json!(1000)), ("name", json!("x"))])]);
    let s = c.describe("t").unwrap();
    assert_eq!(s.stats.get("id").unwrap().hist.iter().sum::<u64>(), 100);

    c.record_delete("t", &rows);
    let s = c.describe("t").unwrap();
    let id = s.stats.get("id").unwrap();
    assert_eq!(id.lo, None, "删空之后直方图清掉");
    assert_eq!(id.hist.iter().sum::<u64>(), 0);
}

/// 重复值删除保留仍存在的不同值计数
#[test]
fn duplicate_deletion_keeps_distinct_until_last_occurrence() {
    let mut catalog = Catalog::default();
    let duplicate = row(&[("id", json!(1)), ("v", json!(7))]);
    catalog
        .rebuild_stats("t", &[duplicate.clone(), duplicate.clone()])
        .unwrap();
    catalog.record_delete("t", std::slice::from_ref(&duplicate));
    assert_eq!(catalog.describe("t").unwrap().stats["v"].distinct, 1);
    catalog.record_delete("t", &[duplicate]);
    assert_eq!(catalog.describe("t").unwrap().stats["v"].distinct, 0);
}

/// 去重封顶不影响直方图和其他列
#[test]
fn capped_distinct_keeps_histogram_and_other_columns_accurate() {
    let mut catalog = Catalog::default();
    let rows: Vec<Row> = (0..5000)
        .map(|n| row(&[("id", json!(n)), ("v", json!(n % 2))]))
        .collect();
    catalog.rebuild_stats("t", &rows).unwrap();
    let schema = catalog.describe("t").unwrap();
    assert!(schema.stats["id"].capped);
    assert_eq!(schema.stats["id"].hist.iter().sum::<u64>(), 5000);
    assert_eq!(schema.stats["v"].distinct, 2);
    catalog.record_delete("t", &rows[..1000]);
    let schema = catalog.describe("t").unwrap();
    assert_eq!(schema.stats["id"].hist.iter().sum::<u64>(), 4000);
    assert_eq!(schema.stats["v"].distinct, 2);
    catalog.rebuild_stats("t", &rows[1000..]).unwrap();
    assert_eq!(catalog.describe("t").unwrap().stats["id"].distinct, 4000);
}

/// 重建直方图不受行顺序影响
#[test]
fn rebuilt_histogram_has_exact_buckets_in_any_order() {
    let rows: Vec<Row> = (0..160).map(|n| row(&[("v", json!(n))])).collect();
    let mut forward = Catalog::default();
    forward.rebuild_stats("t", &rows).unwrap();
    let mut reverse = Catalog::default();
    let reversed: Vec<Row> = rows.iter().rev().cloned().collect();
    reverse.rebuild_stats("t", &reversed).unwrap();
    let stat = &forward.describe("t").unwrap().stats["v"];
    assert_eq!(stat.hist, vec![10; 16]);
    assert_eq!(stat.hist, reverse.describe("t").unwrap().stats["v"].hist);
    forward
        .record_insert("t", &row(&[("v", json!(10000))]))
        .unwrap();
    forward.record_delete("t", &[row(&[("v", json!(10000))])]);
    forward.rebuild_stats("t", &rows[80..]).unwrap();
    let repaired = &forward.describe("t").unwrap().stats["v"];
    assert_eq!(repaired.lo, Some(80.0));
    assert_eq!(repaired.hi, Some(159.0));
    assert_eq!(repaired.hist, vec![5; 16]);
    assert_eq!(forward.describe("t").unwrap().row_count, 80);
}

/// 老类型名并到新写法，参数保留，未知类型原样
#[test]
fn normalize_type_maps_legacy_names() {
    use chusql_core_storage::catalog::normalize_type;
    assert_eq!(normalize_type("integer"), "int");
    assert_eq!(normalize_type("TEXT"), "str");
    assert_eq!(normalize_type("BOOLEAN"), "bool");
    assert_eq!(normalize_type("varchar(20)"), "varchar(20)");
    assert_eq!(normalize_type("numeric(8,2)"), "decimal(8,2)");
    assert_eq!(normalize_type("real"), "float");
    assert_eq!(normalize_type("weird"), "weird");
}

/// 老格式字典（列里没有新字段）能读进来，规范化后写回新写法
#[test]
fn legacy_catalog_loads_and_normalizes() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("catalog.json");
    std::fs::write(
        &path,
        r#"{"tables":{"legacy":{"columns":[{"name":"id","ty":"integer"},{"name":"name","ty":"text"}]}}}"#,
    )
    .unwrap();

    let mut c = Catalog::load(&path).unwrap();
    let s = c.describe("legacy").unwrap();
    assert_eq!(s.columns.len(), 2);
    assert!(s.columns[0].nullable, "老列默认可空");
    assert!(c.normalize_types().unwrap());
    let types: Vec<&str> = c
        .describe("legacy")
        .unwrap()
        .columns
        .iter()
        .map(|col| col.ty.as_str())
        .collect();
    assert_eq!(types, vec!["int", "str"]);
    assert!(!c.normalize_types().unwrap(), "第二次没有可改的");
}
