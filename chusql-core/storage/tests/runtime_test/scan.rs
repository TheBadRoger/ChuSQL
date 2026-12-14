use super::*;

// 列投影、分片扫描与并发隔离。

/// 扫描能按列投影，空列返回空行
#[test]
fn scan_projects_columns_and_preserves_empty_rows() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"items","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"items","rows":[{"id":1,"name":"one"},{"id":2,"name":null}]}),
    )?;
    for (columns, expected) in [
        (
            serde_json::json!(["name"]),
            serde_json::json!([{"name":"one"},{"name":null}]),
        ),
        (serde_json::json!([]), serde_json::json!([{}, {}])),
    ] {
        let result: serde_json::Value = serde_json::from_str(&send(
            &c,
            &serde_json::json!({"method":"scan","table":"items","columns":columns}).to_string(),
        ))?;
        assert_eq!(result["rows"], expected);
    }
    let bad: serde_json::Value = serde_json::from_str(&send(
        &c,
        r#"{"method":"scan","table":"items","columns":["missing"]}"#,
    ))?;
    assert_eq!(bad["status"], "error");
    Ok(())
}

/// 分片扫描按页序拼接后与整表扫描逐行一致
#[test]
fn scan_shard_concatenates_to_the_whole_scan() -> Result<(), Box<dyn std::error::Error>> {
    let (c, data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"wide","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"}]}),
    )?;
    let rows: Vec<serde_json::Value> = (1..=1200)
        .map(|i| serde_json::json!({"id": i, "name": format!("row-{i:04}")}))
        .collect();
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"wide","rows":rows}),
    )?;
    let heap_bytes = std::fs::metadata(data.path().join("databases/main/wide.db"))?.len();
    assert!(
        heap_bytes > 4 * 4096,
        "分片要有意义得多页，实际只有 {heap_bytes} 字节"
    );
    let whole: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"wide"}"#))?;
    let all = whole["rows"].as_array().expect("rows").clone();
    assert_eq!(all.len(), 1200);
    for shards in [1, 3, 4, 7, 16] {
        let mut merged = Vec::new();
        for shard in 0..shards {
            let request = serde_json::json!({"method":"scan_shard","table":"wide","shard":shard,"shards":shards});
            let part: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
            assert_eq!(
                part["status"], "rows",
                "shards={shards} shard={shard}: {part}"
            );
            merged.extend(part["rows"].as_array().expect("rows").iter().cloned());
        }
        assert_eq!(
            serde_json::Value::Array(merged),
            serde_json::Value::Array(all.clone()),
            "{shards} 个分片拼接后必须与整表同序"
        );
    }
    Ok(())
}

/// 分片扫描支持投影与空列，越界分片和未知名都明确报错
#[test]
fn scan_shard_projects_columns_and_rejects_bad_ranges() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"items","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"}]}),
    )?;
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"items","rows":[{"id":1,"name":"one"},{"id":2,"name":null}]}),
    )?;
    for (columns, expected) in [
        (
            serde_json::json!(["name"]),
            serde_json::json!([{"name":"one"},{"name":null}]),
        ),
        (serde_json::json!([]), serde_json::json!([{}, {}])),
    ] {
        let mut merged = Vec::new();
        for shard in 0..3 {
            let request = serde_json::json!({"method":"scan_shard","table":"items","columns":columns,"shard":shard,"shards":3});
            let part: serde_json::Value = serde_json::from_str(&send(&c, &request.to_string()))?;
            assert_eq!(part["status"], "rows", "{part}");
            merged.extend(part["rows"].as_array().expect("rows").iter().cloned());
        }
        assert_eq!(serde_json::Value::Array(merged), expected);
    }
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"blank","columns":[{"name":"id","ty":"int"}]}),
    )?;
    for (line, why) in [
        (
            r#"{"method":"scan_shard","table":"blank","shard":0,"shards":4}"#,
            "空表",
        ),
        (
            r#"{"method":"scan_shard","table":"items","shard":3,"shards":3}"#,
            "分片号越界",
        ),
        (
            r#"{"method":"scan_shard","table":"items","shard":0,"shards":0}"#,
            "分片数为零",
        ),
        (
            r#"{"method":"scan_shard","table":"missing","shard":0,"shards":2}"#,
            "未知表",
        ),
        (
            r#"{"method":"scan_shard","table":"items","columns":["missing"],"shard":0,"shards":2}"#,
            "未知列",
        ),
    ] {
        let result: serde_json::Value = serde_json::from_str(&send(&c, line))?;
        if why == "空表" {
            assert_eq!(result["rows"], serde_json::json!([]), "{line}");
        } else {
            assert_eq!(result["status"], "error", "{why}: {line} -> {result}");
        }
    }
    Ok(())
}

/// 多线程并发分片读同一实例，各分片结果与整表一致
#[test]
fn concurrent_shard_reads_share_one_instance() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"wide","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"}]}),
    )?;
    let rows: Vec<serde_json::Value> = (1..=600)
        .map(|i| serde_json::json!({"id": i, "name": format!("row-{i:04}")}))
        .collect();
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"wide","rows":rows}),
    )?;

    let storage = Arc::clone(&c);
    let shards = 4;
    let parts = std::thread::scope(|scope| {
        let handles: Vec<_> = (0..shards)
            .map(|shard| {
                let storage = Arc::clone(&storage);
                scope.spawn(move || {
                    let request = format!(
                        r#"{{"method":"scan_shard","database":"{FIXTURE_DATABASE}","table":"wide","shard":{shard},"shards":{shards}}}"#
                    );
                    let mut rows = Vec::new();
                    for _ in 0..4 {
                        let reply = storage.request_line(&request);
                        let value: serde_json::Value = serde_json::from_str(&reply).expect("json");
                        assert_eq!(value["status"], "rows", "{reply}");
                        rows = value["rows"].as_array().expect("rows").clone();
                    }
                    rows
                })
            })
            .collect();
        handles
            .into_iter()
            .map(|h| h.join().expect("worker thread"))
            .collect::<Vec<_>>()
    });

    let whole: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"wide"}"#))?;
    let merged: Vec<serde_json::Value> = parts.into_iter().flatten().collect();
    assert_eq!(merged.len(), 600, "并发分片不能丢行");
    assert_eq!(serde_json::Value::Array(merged), whole["rows"]);
    Ok(())
}

/// 分片读与同表写并发时读者只看到一致快照
#[test]
fn concurrent_shard_reads_exclude_writers() -> Result<(), Box<dyn std::error::Error>> {
    let (c, _data) = start_server();
    request_ok(
        &c,
        serde_json::json!({"method":"create_table","table":"wide","columns":[{"name":"id","ty":"int"},{"name":"name","ty":"str"}]}),
    )?;
    let rows: Vec<serde_json::Value> = (1..=400)
        .map(|i| serde_json::json!({"id": i, "name": format!("row-{i:04}")}))
        .collect();
    request_ok(
        &c,
        serde_json::json!({"method":"insert_batch","table":"wide","rows":rows}),
    )?;

    let storage = Arc::clone(&c);
    let shards = 3;
    let inserted = 20;
    std::thread::scope(|scope| {
        let writer = {
            let storage = Arc::clone(&storage);
            scope.spawn(move || {
                for i in 401..=400 + inserted {
                    let request = format!(
                        r#"{{"method":"insert","database":"{FIXTURE_DATABASE}","table":"wide","row":{{"id":{i},"name":"row-{i:04}"}}}}"#
                    );
                    let reply = storage.request_line(&request);
                    let value: serde_json::Value = serde_json::from_str(&reply).expect("json");
                    assert_eq!(value["status"], "ok", "{reply}");
                }
            })
        };
        let readers: Vec<_> = (0..3)
            .map(|_| {
                let storage = Arc::clone(&storage);
                scope.spawn(move || {
                    let mut seen = Vec::new();
                    for _ in 0..8 {
                        let mut total = 0usize;
                        for shard in 0..shards {
                            let request = format!(
                                r#"{{"method":"scan_shard","database":"{FIXTURE_DATABASE}","table":"wide","shard":{shard},"shards":{shards}}}"#
                            );
                            let reply = storage.request_line(&request);
                            let value: serde_json::Value = serde_json::from_str(&reply).expect("json");
                            assert_eq!(value["status"], "rows", "{reply}");
                            total += value["rows"].as_array().expect("rows").len();
                        }
                        seen.push(total);
                    }
                    seen
                })
            })
            .collect();
        for reader in readers {
            let seen: Vec<usize> = reader.join().expect("reader thread");
            assert!(
                seen.iter().all(|n| (400..=400 + inserted).contains(n)),
                "分片读看到越界行数: {seen:?}"
            );
            assert!(
                seen.windows(2).all(|pair| pair[0] <= pair[1]),
                "并发写时快照行数倒退: {seen:?}"
            );
        }
        writer.join().expect("writer thread");
    });

    let whole: serde_json::Value =
        serde_json::from_str(&send(&c, r#"{"method":"scan","table":"wide"}"#))?;
    assert_eq!(
        whole["rows"].as_array().expect("rows").len(),
        400 + inserted
    );
    Ok(())
}
