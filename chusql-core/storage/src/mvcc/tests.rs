use super::*;
use serde_json::json;
use std::sync::Arc;

// 验证版本可见性、并发行锁及持久化边界。

/// 构造有主键和唯一用户名的表结构
fn schema() -> TableSchemaWire {
    serde_json::from_value(json!({"table":"items","object_id":1,"schema_version":"1",
        "columns":[{"name":"id","ty":"Int","primary_key":true},
                   {"name":"name","ty":"String","unique":true}]}))
    .unwrap()
}

/// 构造两条固定身份的测试行
fn rows(first: &str, second: &str) -> Vec<Row> {
    [json!({"id":1,"name":first}), json!({"id":2,"name":second})]
        .into_iter()
        .map(|row| serde_json::from_value(row).unwrap())
        .collect()
}

/// 建立最终行集计划
fn replace(rows: Vec<Row>) -> Vec<StorageOp> {
    vec![StorageOp::Replace {
        table: "items".into(),
        rows,
    }]
}

/// 拒绝扫描与历史快照访问当前索引
fn no_lookup(
    _: &str,
    _: Option<&KeyRange<'_>>,
    _: usize,
    _: Option<&[String]>,
) -> io::Result<Option<Vec<Row>>> {
    panic!("unexpected current index lookup")
}

/// 当前快照走索引，历史快照保留改键前的行
#[test]
fn point_reads_follow_snapshot_and_project_after_matching() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (token, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
    let names = ["items".into()];
    let columns = HashMap::from([("items".into(), vec!["name".into()])]);
    let point = |id| SnapshotSlice {
        ids: None,
        range: Some(SnapshotRange {
            column: "id".into(),
            lo: Some((json!(id), true)),
            hi: Some((json!(id), true)),
        }),
        limit: None,
    };
    let (_, hit) = mvcc.read(
        None,
        &token,
        &names,
        &columns,
        Some(&point(1)),
        |name, range, _, selected| {
            assert_eq!(name, "items");
            assert!(range.unwrap().matches(&rows("a", "b")[0]));
            Ok(Some(vec![project(&rows("a", "b")[0], selected)]))
        },
    )?;
    assert_eq!(hit[0].1, [HashMap::from([("name".into(), json!("a"))])]);
    let (_, miss) = mvcc.read(
        None,
        &token,
        &names,
        &columns,
        Some(&point(3)),
        |_, _, _, _| Ok(Some(vec![])),
    )?;
    assert!(miss[0].1.is_empty());
    let mut next = rows("new", "b");
    next[0].insert("id".into(), json!(3));
    mvcc.publish(2, vec![(schema(), next)])?;
    assert_eq!(
        mvcc.read(None, &token, &names, &columns, Some(&point(1)), no_lookup)?
            .1,
        hit
    );
    assert_eq!(
        mvcc.read(None, &token, &names, &columns, Some(&point(3)), no_lookup)?
            .1,
        miss
    );
    mvcc.finish(&token)?;
    assert!(
        mvcc.read(None, &token, &names, &columns, Some(&point(1)), no_lookup)
            .is_err()
    );
    Ok(())
}

/// 宽范围退回完整版本集，先筛选再投影和截断
#[test]
fn wide_slice_keeps_heap_order_and_validates_bounds() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let dir = directory.path();
    let mvcc = Mvcc::open(dir)?;
    let mut heap = crate::heap::HeapTable::open_indexed(
        dir.join("items.db"),
        dir.join("items.idx"),
        4096,
        16,
        4,
    )?;
    let data: Vec<Row> = (1..=600)
        .rev()
        .map(|id| {
            HashMap::from([
                ("id".into(), json!(id)),
                ("name".into(), json!(id.to_string())),
            ])
        })
        .collect();
    heap.replace_all(&data)?;
    mvcc.publish(1, vec![(schema(), data)])?;
    let (token, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
    let names = ["items".into()];
    let columns = HashMap::from([("items".into(), vec!["name".into()])]);
    let slice = |upper| SnapshotSlice {
        ids: None,
        range: Some(SnapshotRange {
            column: "id".into(),
            lo: None,
            hi: Some((upper, false)),
        }),
        limit: Some(2),
    };
    let (_, result) = mvcc.read(
        None,
        &token,
        &names,
        &columns,
        Some(&slice(json!(599))),
        |_, range, limit, selected| {
            let found = heap.snapshot_rows(range, limit, selected, None)?;
            assert!(found.is_none());
            Ok(found)
        },
    )?;
    assert_eq!(
        result[0].1,
        ["598", "597"].map(|name| HashMap::from([("name".into(), json!(name))]))
    );
    assert!(
        mvcc.read(
            None,
            &token,
            &names,
            &columns,
            Some(&slice(json!("599"))),
            no_lookup
        )
        .is_err()
    );
    mvcc.finish(&token)
}

/// 多表共享预算，投影和历史前缀只计返回行
#[test]
fn snapshot_budget_is_shared_and_resets_after_failure() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    let mut second = schema();
    second.table = "other".into();
    second.object_id = 2;
    let tables = vec![(schema(), rows("a", "b")), (second.clone(), rows("c", "d"))];
    mvcc.publish(1, tables)?;
    let (token, _, _) = mvcc.begin_selected(vec![schema(), second], false, Some(&[]))?;
    let names = ["items".to_owned(), "other".to_owned()];
    let columns = HashMap::from([
        ("items".into(), vec!["id".into()]),
        ("other".into(), vec!["id".into()]),
    ]);
    let err = mvcc
        .read(Some(447), &token, &names, &columns, None, no_lookup)
        .unwrap_err();
    assert_eq!(err.to_string(), "query_memory_limit: snapshot");
    let (_, result) = mvcc.read(Some(448), &token, &names, &columns, None, no_lookup)?;
    assert_eq!(result[1].1.len(), 2);
    mvcc.publish(2, vec![(schema(), rows("new", "values"))])?;
    let prefix = SnapshotSlice {
        ids: None,
        range: None,
        limit: Some(1),
    };
    let (_, result) = mvcc.read(
        Some(112),
        &token,
        &names[..1],
        &columns,
        Some(&prefix),
        no_lookup,
    )?;
    assert_eq!(result[0].1, [HashMap::from([("id".into(), json!(1))])]);
    mvcc.finish(&token)
}

/// 延迟加载仍读取原始快照且投影不改变行数
#[test]
fn lazy_reads_keep_snapshot_and_project_columns() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (token, initial, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
    assert!(initial[0].1.is_empty());
    mvcc.publish(2, vec![(schema(), rows("aa", "bb"))])?;
    let columns = HashMap::from([("items".to_owned(), vec!["name".to_owned()])]);
    let (_, projected) = mvcc.read(None, &token, &["items".into()], &columns, None, no_lookup)?;
    assert_eq!(
        projected[0].1,
        vec![
            HashMap::from([("name".into(), json!("a"))]),
            HashMap::from([("name".into(), json!("b"))])
        ]
    );
    let (_, complete) = mvcc.read(
        None,
        &token,
        &["items".into()],
        &HashMap::new(),
        None,
        no_lookup,
    )?;
    assert_eq!(complete[0].1, rows("a", "b"));
    let (_, empty) = mvcc.read(
        None,
        &token,
        &["items".into()],
        &HashMap::from([("items".into(), Vec::new())]),
        None,
        no_lookup,
    )?;
    assert_eq!(empty[0].1.len(), 2);
    assert!(empty[0].1.iter().all(HashMap::is_empty));
    assert!(
        mvcc.read(
            None,
            &token,
            &["missing".into()],
            &HashMap::new(),
            None,
            no_lookup
        )
        .is_err()
    );
    mvcc.finish(&token)?;
    assert!(
        mvcc.read(
            None,
            &token,
            &["items".into()],
            &HashMap::new(),
            None,
            no_lookup
        )
        .is_err()
    );
    Ok(())
}

/// 重启时已过期的版本不留到首次查询回收
#[test]
fn reopen_reclaims_versions_pinned_by_lost_transactions() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
    mvcc.publish(2, vec![(schema(), rows("new", "b"))])?;
    drop(mvcc);
    let reopened = Mvcc::open(directory.path())?;
    let state = reopened.state.lock().unwrap();
    assert_eq!(state.pruned_through, 2);
    assert!(
        state.durable.tables[&1]
            .rows
            .values()
            .all(|chain| chain.len() == 1)
    );
    assert_eq!(
        visible(&state.durable.tables[&1], 2)[0].1.row["name"],
        "new"
    );
    Ok(())
}

/// 部分表发布与增量重开保留未修改表及旧版本
#[test]
fn changed_table_deltas_preserve_other_tables_and_reopen() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    let mut other = schema();
    other.table = "other".into();
    other.object_id = 2;
    let schemas = vec![schema(), other.clone()];
    mvcc.publish(1, vec![(schema(), rows("a", "b")), (other, rows("x", "y"))])?;
    let (token, _, _) = mvcc.begin_selected(schemas.clone(), false, Some(&[]))?;
    mvcc.publish_changed(2, schemas.clone(), vec![(schema(), rows("aa", "b"))])?;
    let base: Durable = serde_json::from_slice(&std::fs::read(directory.path().join("mvcc.json"))?)
        .map_err(io::Error::other)?;
    assert_eq!(base.csn, 1);
    assert!(directory.path().join("mvcc.delta").metadata()?.len() > 0);
    let (_, old) = mvcc.read(
        None,
        &token,
        &["items".into()],
        &HashMap::new(),
        None,
        no_lookup,
    )?;
    assert_eq!(old[0].1, rows("a", "b"));
    mvcc.finish(&token)?;
    drop(mvcc);
    let reopened = Mvcc::open(directory.path())?;
    let (_, latest, csn) = reopened.begin(schemas, false)?;
    assert_eq!(csn, 2);
    assert_eq!(latest[0].1, rows("aa", "b"));
    assert_eq!(latest[1].1, rows("x", "y"));
    // 同一已提交组重放不再改变可见行。
    reopened.publish_changed(2, vec![schema()], vec![(schema(), rows("aa", "b"))])?;
    drop(reopened);
    assert_eq!(Mvcc::open(directory.path())?.csn()?, 2);
    Ok(())
}

/// 完整记录损坏拒绝打开，撕裂尾部可恢复并继续追加
#[test]
fn delta_corruption_and_torn_tail_are_distinguished() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
    drop(mvcc);
    let path = directory.path().join("mvcc.delta");
    let valid = std::fs::read(&path)?;
    OpenOptions::new()
        .append(true)
        .open(&path)?
        .write_all(b"partial frame")?;
    let reopened = Mvcc::open(directory.path())?;
    assert_eq!(reopened.csn()?, 2);
    assert_eq!(std::fs::read(&path)?, valid);
    reopened.publish(3, vec![(schema(), rows("aaa", "b"))])?;
    drop(reopened);
    assert_eq!(Mvcc::open(directory.path())?.csn()?, 3);
    let mut corrupt = std::fs::read(&path)?;
    corrupt[0] = if corrupt[0] == b'0' { b'1' } else { b'0' };
    std::fs::write(&path, corrupt)?;
    assert!(Mvcc::open(directory.path()).is_err());
    std::fs::write(&path, valid)?;
    std::fs::remove_file(directory.path().join("mvcc.json"))?;
    assert!(Mvcc::open(directory.path()).is_err());
    Ok(())
}

/// 旧快照升级与日志归并中断均可重复打开
#[test]
fn legacy_snapshot_and_compacted_delta_remain_readable() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
    let mut durable = mvcc.state.lock().unwrap().durable.clone();
    mvcc.persist_snapshot(&durable)?;
    // 快照已发布而旧增量尚未截断。
    drop(mvcc);
    assert_eq!(Mvcc::open(directory.path())?.csn()?, 2);
    durable.format = 1;
    std::fs::write(
        directory.path().join("mvcc.json"),
        serde_json::to_vec(&durable).unwrap(),
    )?;
    let migrated = Mvcc::open(directory.path())?;
    migrated.publish(3, vec![(schema(), rows("aaa", "b"))])?;
    drop(migrated);
    assert_eq!(Mvcc::open(directory.path())?.csn()?, 3);
    Ok(())
}

/// 发布后旧快照保留且不同行修改可合并
#[test]
fn snapshots_merge_disjoint_rows_and_survive_restart() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (first, snapshot, _) = mvcc.begin(vec![schema()], false)?;
    let (second, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.lock(&first, &replace(rows("aa", "b")), &[])?;
    mvcc.lock(&second, &replace(rows("a", "bb")), &[])?;
    mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
    mvcc.finish(&first)?;
    let merged = mvcc.preview(&second, vec![schema()], false)?;
    assert_eq!(snapshot[0].1, rows("a", "b"));
    assert!(merged[0].1.contains(&rows("aa", "bb")[0]));
    assert!(merged[0].1.contains(&rows("aa", "bb")[1]));
    assert_eq!(mvcc.commit_ops(&second)?.len(), 2);
    mvcc.publish(3, vec![(schema(), merged[0].1.clone())])?;
    mvcc.finish(&second)?;
    drop(mvcc);
    let reopened = Mvcc::open(directory.path())?;
    let (_, latest, csn) = reopened.begin(vec![schema()], false)?;
    assert_eq!(csn, 3);
    assert_eq!(latest, merged);
    Ok(())
}

/// 集合去重后按快照行序定位，改键后拒绝覆盖
#[test]
fn patch_resolves_snapshot_order_and_rejects_rekey() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    let initial = rows("a", "b");
    mvcc.publish(1, vec![(schema(), initial.clone())])?;
    let (token, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
    let target = SnapshotSlice {
        ids: Some(vec![2, 1, 2, 99]),
        range: None,
        limit: None,
    };
    let patch = |rows| StorageOp::Patch {
        table: "items".into(),
        target: target.clone(),
        rows,
    };
    assert!(mvcc.lock(&token, &[patch(vec![Row::new()])], &[]).is_err());
    let invalid = serde_json::from_value(json!([{"unknown":1},{}]))?;
    assert!(mvcc.lock(&token, &[patch(invalid)], &[]).is_err());
    let mut moved = initial.clone();
    moved[0].insert("id".into(), json!(3));
    mvcc.publish(2, vec![(schema(), moved)])?;
    let (_, selected) = mvcc.read(
        None,
        &token,
        &["items".into()],
        &HashMap::new(),
        Some(&target),
        no_lookup,
    )?;
    assert_eq!(selected[0].1, initial);
    let err = mvcc.lock(&token, &[patch(Vec::new())], &[]).unwrap_err();
    assert!(err.to_string().contains("serialization_failure"));
    mvcc.finish(&token)
}

/// 级联删除一次发布，重开后保留新增行号及旧行序
#[test]
fn keyed_group_keeps_snapshot_and_reopens_together() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let parent = schema();
    let mut child = schema();
    child.table = "child".into();
    child.object_id = 2;
    let schemas = vec![parent.clone(), child.clone()];
    let initial = rows("a", "b");
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(
        1,
        schemas
            .iter()
            .map(|s| (s.clone(), initial.clone()))
            .collect(),
    )?;
    let (reader, _, _) = mvcc.begin_selected(schemas.clone(), false, Some(&[]))?;
    let added: Vec<Row> = serde_json::from_value(json!([{"id":3,"name":"c"}]))?;
    assert!(mvcc.publish_keyed(2, &[(&child, &[], &added)])?);
    assert!(mvcc.publish_keyed(
        3,
        &[(&parent, &initial[..1], &[]), (&child, &initial[..1], &[])]
    )?);
    let (_, old) = mvcc.read(
        None,
        &reader,
        &["items".into(), "child".into()],
        &HashMap::new(),
        None,
        no_lookup,
    )?;
    assert_eq!(old[0].1, initial);
    assert_eq!(old[1].1, initial);
    mvcc.finish(&reader)?;
    drop(mvcc);
    for _ in 0..2 {
        let reopened = Mvcc::open(directory.path())?;
        let (token, current, csn) = reopened.begin(schemas.clone(), false)?;
        assert_eq!(csn, 3);
        assert_eq!(current[0].1, initial[1..]);
        assert_eq!(current[1].1, [initial[1].clone(), added[0].clone()]);
        reopened.finish(&token)?;
    }
    Ok(())
}

/// 同键发布保留旧快照与稳定行号，重新暂存使预览失效
#[test]
fn keyed_publish_preserves_versions_and_invalidates_preview() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    let initial = rows("a", "b");
    mvcc.publish(1, vec![(schema(), initial.clone())])?;
    let (reader, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
    let (writer, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
    let delete = StorageOp::Delete {
        table: "items".into(),
        ids: vec![1],
    };
    mvcc.lock(&writer, std::slice::from_ref(&delete), &[])?;
    assert!(mvcc.preview(&writer, vec![schema()], true)?[0].1.is_empty());
    let replacement = rows("new", "b");
    let insert = StorageOp::Upsert {
        table: "items".into(),
        rows: replacement[..1].to_vec(),
    };
    mvcc.lock(&writer, &[delete, insert], &[])?;
    assert!(
        mvcc.state.lock().unwrap().transactions[&writer]
            .preview
            .is_none()
    );
    // name 是唯一键，修改后请求局部预览仍需完整行集。
    assert_eq!(mvcc.preview(&writer, vec![schema()], true)?[0].1.len(), 2);
    assert_eq!(mvcc.commit_ops(&writer)?.len(), 2);
    assert!(mvcc.publish_keyed(2, &[(&schema(), &initial[..1], &replacement[..1])])?);
    mvcc.finish(&writer)?;
    let (_, old) = mvcc.read(
        None,
        &reader,
        &["items".into()],
        &HashMap::new(),
        None,
        no_lookup,
    )?;
    assert_eq!(old[0].1, initial);
    {
        let state = mvcc.state.lock().unwrap();
        let h = &state.durable.tables[&1];
        assert_eq!(h.ids[&1], Some(1));
        assert_eq!(h.rows[&1].len(), 2);
        assert_eq!(h.rows[&2].len(), 1);
        assert_eq!(h.rows[&2][0].begin, 1);
    }
    mvcc.finish(&reader)?;
    assert_eq!(
        mvcc.state.lock().unwrap().durable.tables[&1].rows[&1].len(),
        1
    );
    let (stale, _, _) = mvcc.begin_selected(vec![schema()], false, Some(&[]))?;
    mvcc.lock(
        &stale,
        &[StorageOp::Delete {
            table: "items".into(),
            ids: vec![1],
        }],
        &[],
    )?;
    mvcc.preview(&stale, vec![schema()], true)?;
    assert!(mvcc.publish_keyed(3, &[(&schema(), &initial[1..], &[])])?);
    assert!(
        mvcc.commit_ops(&stale)
            .unwrap_err()
            .to_string()
            .contains("commit point changed")
    );
    mvcc.finish(&stale)?;
    drop(mvcc);
    let reopened = Mvcc::open(directory.path())?;
    let (_, current, _) = reopened.begin(vec![schema()], false)?;
    assert_eq!(current[0].1, replacement[..1]);
    Ok(())
}

/// 无键重复行按原序匹配并保留未改行身份
#[test]
fn keyless_duplicates_match_in_order() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    let mut table = schema();
    table.columns.remove(0);
    table.columns[0].unique = false;
    let a = Row::from([("name".into(), json!("a"))]);
    let b = Row::from([("name".into(), json!("b"))]);
    let c = Row::from([("name".into(), json!("c"))]);
    mvcc.publish(
        1,
        vec![(table.clone(), vec![a.clone(), b.clone(), a.clone()])],
    )?;
    let (token, _, _) = mvcc.begin(vec![table.clone()], false)?;
    let edited = vec![b, a, c];
    mvcc.lock(&token, &replace(edited.clone()), &[])?;
    {
        let state = mvcc.state.lock().unwrap();
        let held = &state.transactions[&token].held;
        assert_eq!(held.get(&Key::Row(1, 3)), Some(&true));
        assert!(!held.contains_key(&Key::Row(1, 1)));
    }
    mvcc.publish(2, vec![(table, edited)])?;
    mvcc.finish(&token)?;
    let state = mvcc.state.lock().unwrap();
    let ids: Vec<_> = visible(&state.durable.tables[&1], 2)
        .into_iter()
        .map(|(id, _)| id)
        .collect();
    assert_eq!(ids, [2, 1, 4]);
    Ok(())
}

/// 批量加锁先报告旧版本冲突再等后续锁
#[test]
fn stale_row_fails_before_waiting_for_next_lock() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (stale, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
    let (owner, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.lock(&owner, &replace(rows("aa", "bb")), &[])?;
    let error = mvcc
        .lock(&stale, &replace(rows("x", "y")), &[])
        .unwrap_err();
    assert_eq!(
        error.to_string(),
        "serialization_failure: row version changed"
    );
    mvcc.finish(&stale)?;
    mvcc.finish(&owner)
}

/// 写锁等待释放后拒绝旧版本更新
#[test]
fn waiter_rechecks_version_after_owner_commits() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Arc::new(Mvcc::open(directory.path())?);
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (first, _, _) = mvcc.begin(vec![schema()], false)?;
    let (second, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.lock(&first, &replace(rows("aa", "b")), &[])?;
    let worker = Arc::clone(&mvcc);
    let waiting = second.clone();
    let thread = std::thread::spawn(move || worker.lock(&waiting, &replace(rows("ab", "b")), &[]));
    let deadline = Instant::now() + Duration::from_secs(2);
    loop {
        if !mvcc.state.lock().unwrap().transactions[&second]
            .waiting
            .is_empty()
        {
            break;
        }
        assert!(Instant::now() < deadline, "waiter did not enter lock wait");
        std::thread::yield_now();
    }
    mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
    mvcc.finish(&first)?;
    assert!(
        thread
            .join()
            .unwrap()
            .unwrap_err()
            .to_string()
            .contains("serialization_failure")
    );
    mvcc.finish(&second)?;
    Ok(())
}

/// 等待环中止一个事务并唤醒另一个
#[test]
fn deadlock_aborts_victim_and_releases_locks() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Arc::new(Mvcc::open(directory.path())?);
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (first, _, _) = mvcc.begin(vec![schema()], false)?;
    let (second, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.lock(&first, &replace(rows("aa", "b")), &[])?;
    mvcc.lock(&second, &replace(rows("a", "bb")), &[])?;
    let worker = Arc::clone(&mvcc);
    let waiting = first.clone();
    let thread = std::thread::spawn(move || worker.lock(&waiting, &replace(rows("aa", "bb")), &[]));
    let deadline = Instant::now() + Duration::from_secs(2);
    loop {
        if !mvcc.state.lock().unwrap().transactions[&first]
            .waiting
            .is_empty()
        {
            break;
        }
        assert!(Instant::now() < deadline, "waiter did not enter lock wait");
        std::thread::yield_now();
    }
    assert!(
        mvcc.lock(&second, &replace(rows("aa", "bb")), &[])
            .unwrap_err()
            .to_string()
            .contains("deadlock_detected")
    );
    thread.join().unwrap()?;
    assert!(mvcc.preview(&second, vec![schema()], false).is_err());
    mvcc.finish(&first)?;
    mvcc.finish(&second)?;
    Ok(())
}

/// 取消等待者会唤醒请求并释放其旧锁
#[test]
fn rollback_cancels_waiting_request() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Arc::new(Mvcc::open(directory.path())?);
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (owner, _, _) = mvcc.begin(vec![schema()], false)?;
    let (waiter, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.lock(&owner, &replace(rows("aa", "b")), &[])?;
    let worker = Arc::clone(&mvcc);
    let waiting = waiter.clone();
    let thread = std::thread::spawn(move || worker.lock(&waiting, &replace(rows("ab", "b")), &[]));
    let deadline = Instant::now() + Duration::from_secs(2);
    loop {
        if !mvcc.state.lock().unwrap().transactions[&waiter]
            .waiting
            .is_empty()
        {
            break;
        }
        assert!(Instant::now() < deadline);
        std::thread::yield_now();
    }
    mvcc.finish(&waiter)?;
    assert!(
        thread
            .join()
            .unwrap()
            .unwrap_err()
            .to_string()
            .contains("no longer exists")
    );
    mvcc.finish(&owner)?;
    assert_eq!(mvcc.oldest_snapshot()?, None);
    Ok(())
}

/// 超时中止并释放已有行锁
#[test]
fn lock_timeout_aborts_transaction() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (owner, _, _) = mvcc.begin(vec![schema()], false)?;
    let (waiter, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.lock(&owner, &replace(rows("aa", "b")), &[])?;
    let error = mvcc
        .lock(&waiter, &replace(rows("ab", "b")), &[])
        .unwrap_err();
    assert!(error.to_string().starts_with("lock_timeout:"));
    assert!(
        mvcc.state.lock().unwrap().transactions[&waiter]
            .held
            .is_empty()
    );
    mvcc.finish(&owner)?;
    mvcc.finish(&waiter)?;
    Ok(())
}

/// 活跃旧快照阻止回收，结束后释放过期版本
#[test]
fn old_snapshot_pins_versions_until_finish() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (token, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.publish(2, vec![(schema(), rows("aa", "b"))])?;
    let (newer, _, _) = mvcc.begin(vec![schema()], false)?;
    mvcc.finish(&newer)?;
    {
        let state = mvcc.state.lock().unwrap();
        assert_eq!(
            visible(&state.durable.tables[&1], 1)[0].1.row,
            rows("a", "b")[0]
        );
        assert!(
            state.durable.tables[&1]
                .rows
                .values()
                .any(|chain| chain.len() == 2)
        );
    }
    mvcc.finish(&token)?;
    let state = mvcc.state.lock().unwrap();
    assert!(
        state.durable.tables[&1]
            .rows
            .values()
            .all(|chain| chain.len() == 1)
    );
    Ok(())
}

/// 串行化事务拒绝读依赖中的幻行
#[test]
fn serializable_rejects_changed_read_dependency() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (token, _, _) = mvcc.begin(vec![schema()], true)?;
    mvcc.lock(&token, &replace(rows("aa", "b")), &["items".into()])?;
    let mut inserted = rows("a", "b");
    inserted.push(serde_json::from_value(json!({"id":3,"name":"c"})).unwrap());
    mvcc.publish(2, vec![(schema(), inserted)])?;
    assert!(
        mvcc.preview(&token, vec![schema()], false)
            .unwrap_err()
            .to_string()
            .contains("serializable read changed")
    );
    Ok(())
}

/// 同表无关写入可提交，空区间的幻行必须拒绝
#[test]
fn serializable_tracks_predicates_and_empty_ranges() -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let mvcc = Mvcc::open(directory.path())?;
    mvcc.publish(1, vec![(schema(), rows("a", "b"))])?;
    let (token, _, _) = mvcc.begin_selected(vec![schema()], true, Some(&[]))?;
    let names = ["items".into()];
    for (lower, upper) in [(1, 1), (3, 5)] {
        let range = SnapshotRange {
            column: "id".into(),
            lo: Some((json!(lower), true)),
            hi: Some((json!(upper), true)),
        };
        let slice = SnapshotSlice {
            ids: None,
            range: Some(range),
            limit: None,
        };
        mvcc.read(
            None,
            &token,
            &names,
            &HashMap::new(),
            Some(&slice),
            |_, _, _, _| Ok(None),
        )?;
    }
    mvcc.lock(&token, &replace(rows("edited", "b")), &names)?;
    let mut concurrent = rows("a", "unrelated");
    mvcc.publish(2, vec![(schema(), concurrent.clone())])?;
    mvcc.preview(&token, vec![schema()], false)?;
    concurrent.push(serde_json::from_value(json!({"id":4,"name":"phantom"})).unwrap());
    mvcc.publish(3, vec![(schema(), concurrent)])?;
    assert!(
        mvcc.preview(&token, vec![schema()], false)
            .unwrap_err()
            .to_string()
            .contains("serializable read changed")
    );
    Ok(())
}
