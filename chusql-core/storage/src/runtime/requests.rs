use super::Server;
use super::commit::domain_layers;
use super::databases::parse_bound_number;
use crate::heap::{enum_rank, scalar_int};
use crate::protocol::{
    ColumnStatWire, IndexWire, Request, Response, SchemaColumn, TableSchemaWire, blocked_table,
    valid_storage_name,
};
use crate::wal::WalOp;
use crate::{log_debug, log_warn};
use std::collections::BTreeSet;
use std::sync::atomic::Ordering;

// 在库读写门内分发请求，校验绑定的表身份并返回结构与数据。

/// 将无额外上下文的存储错误转为协议响应
fn request_error(error: std::io::Error) -> Response {
    Response::Error {
        message: error.to_string(),
    }
}

/// 将不返回数据的操作转换为协议响应
fn write_status(result: std::io::Result<()>) -> Response {
    result.map(|()| Response::Ok).unwrap_or_else(request_error)
}

impl Server {
    /// 统一返回写入结果并保留操作名和表名
    fn write_request(&self, action: &str, op: WalOp) -> Response {
        let table = op.table().unwrap_or_default().to_owned();
        match self.write_via_wal(op) {
            Ok(()) => Response::Ok,
            Err(error) => {
                let message = format!("{action} {table}: {error}");
                log_warn!(request, "{}", message);
                Response::Error { message }
            }
        }
    }

    /// 一条请求翻成一条响应：先过读/写门再分发
    pub(super) fn handle_request(&self, req: Request) -> Response {
        // 行锁等待必须在库门之外，提交者才能推进并唤醒等待者。
        if let Request::MvccLock {
            transaction,
            ops,
            reads,
        } = &req
        {
            // 发布期间的临时恢复标记需在持门后复查，等行锁前释放门。
            let result = self
                .gate
                .read()
                .map_err(|_| std::io::Error::other("storage read gate poisoned"))
                .and_then(|_read| self.check_recovery())
                .and_then(|()| self.mvcc.lock(transaction, ops, reads));
            return write_status(result);
        }
        if let Request::MvccRollback { transaction } = &req {
            return write_status(
                self.mvcc
                    .finish(transaction)
                    .and_then(|()| self.collect_retired()),
            );
        }
        if let Request::Compact { table } = &req {
            if !valid_storage_name(table) || blocked_table(table) {
                return Response::Error {
                    message: "reserved system table".into(),
                };
            }
            return write_status(self.online_compact(table));
        }
        if let Request::ApplyTransaction { ops } | Request::MvccCommit { ops, .. } = &req {
            if !req.valid_columns() {
                return Response::Error {
                    message: "invalid column name".into(),
                };
            }
            let commit = match &req {
                Request::MvccCommit {
                    transaction,
                    checkpoint,
                    ..
                } => Some((transaction.as_str(), checkpoint.as_str())),
                _ => None,
            };
            return match self.apply_transaction(ops, commit) {
                Ok(()) => Response::Ok,
                Err(error) => Response::Error {
                    message: if commit.is_some() {
                        error.to_string()
                    } else {
                        format!("apply_transaction: {error}")
                    },
                },
            };
        }
        if concurrent_read(&req) {
            match self.gate.read() {
                Ok(_read) => self.dispatch(req),
                Err(_) => Response::Error {
                    message: "storage read gate poisoned".into(),
                },
            }
        } else {
            match self.gate.write() {
                Ok(_write) => self.dispatch(req),
                Err(_) => Response::Error {
                    message: "storage write gate poisoned".into(),
                },
            }
        }
    }

    /// 持库门时复查绑定身份、版本和列定义
    pub(super) fn validate_bound_schema(
        &self,
        table: &str,
        expected: &crate::protocol::BoundSchema,
    ) -> std::io::Result<()> {
        use std::io::Error;
        if self.recovery_required.load(Ordering::Acquire) {
            return Err(Error::other("storage recovery required"));
        }
        if blocked_table(table) {
            return Err(Error::other("reserved system table"));
        }
        let catalog = self
            .catalog
            .lock()
            .map_err(|_| Error::other("catalog lock poisoned"))?;
        let actual = catalog.describe(table).ok_or_else(|| {
            Error::other(format!("bound query schema changed: {}", expected.table))
        })?;
        match (&expected.database_id, &expected.object_id) {
            (Some(database), Some(object)) => {
                if parse_bound_number(database)? != catalog.database_id
                    || parse_bound_number(object)? != actual.object_id
                {
                    return Err(Error::other(format!(
                        "bound query object changed: {}",
                        expected.table
                    )));
                }
            }
            (None, None) => {}
            _ => return Err(Error::other("incomplete bound object identity")),
        }
        if let Some(version) = &expected.schema_version
            && parse_bound_number(version)? != actual.schema_version
        {
            return Err(Error::other(format!(
                "bound query schema changed: {}",
                expected.table
            )));
        }
        if expected.columns != actual.columns {
            return Err(Error::other(format!(
                "bound query schema changed: {}",
                expected.table
            )));
        }
        Ok(())
    }

    /// 持门后分发一条请求
    pub(super) fn dispatch(&self, req: Request) -> Response {
        if self.recovery_required.load(Ordering::Acquire) && !matches!(req, Request::Ping) {
            return Response::Error {
                message: "storage recovery required".into(),
            };
        }
        if !req.valid_columns() {
            return Response::Error {
                message: "invalid column name".into(),
            };
        }
        if let Some(table) = req.table() {
            if blocked_table(table) {
                return Response::Error {
                    message: "reserved system table".into(),
                };
            }
            if !valid_storage_name(table) {
                return Response::Error {
                    message: "invalid table name".into(),
                };
            }
        }
        match req {
            Request::ValidateWrite { .. } => Response::Ok,
            Request::BootstrapTypes { types } => match self.bootstrap_types(types) {
                Ok(rows) => Response::Rows { rows },
                Err(e) => request_error(e),
            },
            request @ (Request::AccountsList
            | Request::CatalogManage { .. }
            | Request::AccountCreate { .. }
            | Request::IdentityInitialize { .. }
            | Request::RoleCreate { .. }
            | Request::IdentityAlter { .. }
            | Request::AccountReset { .. }
            | Request::AccountLogin { .. }
            | Request::AccountDrop { .. }) => match self.accounts_request(request) {
                Ok(accounts) => Response::Accounts { accounts },
                Err(e) => request_error(e),
            },
            Request::BootstrapSystem {
                user,
                password_hash,
            } => self
                .bootstrap_system(user.as_deref(), password_hash.as_deref())
                .and_then(|_| self.system_status())
                .unwrap_or_else(request_error),
            Request::SystemStatus => self.system_status().unwrap_or_else(request_error),
            Request::Ping => {
                log_debug!(request, "ping");
                Response::Pong
            }

            Request::Scan { table, columns } => {
                log_debug!(request, "scan table={}", table);

                let result = (|| {
                    self.check_columns(&table, columns.as_deref())?;
                    self.with_existing_table(&table, |t| t.scan_columns(columns.as_deref()))
                })();

                match result {
                    Ok(rows) => Response::Rows { rows },
                    Err(e) => {
                        log_warn!(request, "scan {}: {}", table, e);
                        Response::Error {
                            message: format!("scan {}: {}", table, e),
                        }
                    }
                }
            }

            Request::ScanShard {
                table,
                columns,
                shard,
                shards,
                byte_limit,
            } => {
                log_debug!(
                    request,
                    "scan_shard table={} shard={}/{}",
                    table,
                    shard,
                    shards
                );

                let result = (|| {
                    self.check_columns(&table, columns.as_deref())?;
                    self.scan_shard(&table, columns.as_deref(), shard, shards, byte_limit)
                })();

                match result {
                    Ok(rows) => Response::Rows { rows },
                    Err(e) => {
                        log_warn!(request, "scan {} shard {}/{}: {}", table, shard, shards, e);
                        Response::Error {
                            message: format!("scan {}: {}", table, e),
                        }
                    }
                }
            }

            Request::Insert { table, row } => {
                log_debug!(request, "insert table={}", table);
                self.write_request("insert", WalOp::Insert { table, row })
            }

            Request::InsertBatch { table, rows } => {
                log_debug!(request, "insert_batch table={} rows={}", table, rows.len());
                self.write_request("insert_batch", WalOp::InsertBatch { table, rows })
            }

            Request::DeleteKeys { table, keys } => {
                log_debug!(request, "delete_keys table={} keys={}", table, keys.len());
                self.write_request("delete_keys", WalOp::DeleteKeys { table, keys })
            }

            Request::LookupByIndex { table, column, key } => {
                log_debug!(
                    request,
                    "lookup_by_index table={} column={} key={}",
                    table,
                    column,
                    key
                );
                let indexed = match self.with_existing_table(&table, |t| Ok(t.has_index(&column))) {
                    Ok(v) => v,
                    Err(e) => {
                        log_warn!(request, "lookup_by_index {}: {}", table, e);
                        return Response::Error {
                            message: format!("lookup_by_index {}: {}", table, e),
                        };
                    }
                };
                if !indexed {
                    return Response::NoIndex;
                }
                let found = match scalar_int(&key).or_else(|| enum_rank(&key)) {
                    Some(k) => self.with_table(&table, |t| t.get_all_by_column_key(&column, k)),
                    None => match key.as_str() {
                        Some(s) => self.with_table(&table, |t| t.get_all_by_string_key(&column, s)),
                        None => {
                            return Response::Error {
                                message:
                                    "lookup_by_index: key must be a number, string or valid enum"
                                        .into(),
                            };
                        }
                    },
                };
                match found {
                    Ok(rows) => Response::Rows { rows },
                    Err(e) => {
                        log_warn!(request, "lookup_by_index {}: {}", table, e);
                        Response::Error {
                            message: format!("lookup_by_index {}: {}", table, e),
                        }
                    }
                }
            }

            Request::RangeByIndex {
                table,
                column,
                lo,
                lo_inclusive,
                hi,
                hi_inclusive,
            } => {
                log_debug!(request, "range_by_index table={} column={}", table, column);
                let indexed = match self.with_existing_table(&table, |t| Ok(t.has_index(&column))) {
                    Ok(v) => v,
                    Err(e) => {
                        log_warn!(request, "range_by_index {}: {}", table, e);
                        return Response::Error {
                            message: format!("range_by_index {}: {}", table, e),
                        };
                    }
                };
                if !indexed {
                    return Response::NoIndex;
                }
                let lo = lo.as_ref().map(|v| (v, lo_inclusive));
                let hi = hi.as_ref().map(|v| (v, hi_inclusive));
                match self.with_table(&table, |t| t.scan_range(&column, lo, hi)) {
                    Ok(Some(rows)) => Response::Rows { rows },
                    Ok(None) => Response::NoIndex,
                    Err(e) => {
                        log_warn!(request, "range_by_index {}: {}", table, e);
                        Response::Error {
                            message: format!("range_by_index {}: {}", table, e),
                        }
                    }
                }
            }

            Request::ReplaceAll { table, rows } => {
                log_debug!(request, "replace_all table={} rows={}", table, rows.len());
                self.write_request("replace_all", WalOp::ReplaceAll { table, rows })
            }

            Request::ListTables => {
                log_debug!(request, "list_tables");
                match self.list_tables() {
                    Ok(tables) => Response::Tables { tables },
                    Err(e) => {
                        log_warn!(request, "list_tables: {}", e);
                        Response::Error {
                            message: format!("list_tables: {}", e),
                        }
                    }
                }
            }

            Request::ListCatalog => {
                log_debug!(request, "list_catalog");
                let schemas = self.catalog_schemas();
                Response::Catalog { schemas }
            }

            Request::MvccPreview {
                transaction,
                tables,
                changed_only,
            } => {
                let schemas = self
                    .catalog_schemas()
                    .into_iter()
                    .filter(|schema| {
                        tables
                            .as_ref()
                            .is_none_or(|names| names.contains(&schema.table))
                    })
                    .collect::<Vec<_>>();
                let result = self
                    .mvcc
                    .preview(&transaction, schemas.clone(), changed_only)
                    .and_then(|rows| {
                        Ok(Response::DomainSnapshot {
                            schemas,
                            rows,
                            checkpoint: self.domain_checkpoint()?,
                        })
                    });
                result.unwrap_or_else(request_error)
            }
            Request::MvccRead {
                transaction,
                tables,
                columns,
                slice,
                byte_limit,
            } => match self.mvcc.read(
                byte_limit,
                &transaction,
                &tables,
                &columns,
                slice.as_ref(),
                |name, range, limit, selected| {
                    self.with_existing_table(name, |heap| {
                        heap.snapshot_rows(range, limit, selected, byte_limit)
                    })
                },
            ) {
                Ok((schemas, rows)) => Response::DomainSnapshot {
                    schemas,
                    rows,
                    checkpoint: String::new(),
                },
                Err(error) => request_error(error),
            },
            Request::MvccBegin {
                serializable,
                tables,
                sources,
            } => {
                let result = self.ensure_mvcc().and_then(|()| {
                    let schemas = match sources {
                        Some(names) => self.query_schemas(names)?,
                        None => self.catalog_schemas(),
                    };
                    let checkpoint = self.domain_checkpoint()?;
                    let (transaction, rows, _) = self.mvcc.begin_selected(
                        schemas.clone(),
                        serializable,
                        tables.as_deref(),
                    )?;
                    Ok(Response::MvccSnapshot {
                        transaction,
                        schemas,
                        rows,
                        checkpoint,
                    })
                });
                result.unwrap_or_else(request_error)
            }
            Request::MvccFinishRead { transaction } => {
                let result = self
                    .catalog
                    .lock()
                    .map_err(|_| std::io::Error::other("catalog lock poisoned"))
                    .and_then(|catalog| self.mvcc.finish_read(&transaction, &catalog))
                    .and_then(|()| self.collect_retired());
                write_status(result)
            }
            Request::MvccCommit { .. }
            | Request::ApplyTransaction { .. }
            | Request::MvccLock { .. }
            | Request::MvccRollback { .. } => Response::Error {
                message: "transaction request dispatched under storage gate".into(),
            },
            Request::DatabaseSnapshot { checkpoint } => {
                let result = self.domain_checkpoint().and_then(|current| {
                    if checkpoint.as_deref() == Some(current.as_str()) {
                        Ok(Response::SnapshotUnchanged {
                            checkpoint: current,
                        })
                    } else {
                        self.domain_snapshot()
                    }
                });
                result.unwrap_or_else(request_error)
            }
            Request::SchemaSnapshot { table } => self
                .with_existing_table(&table, |heap| {
                    Ok(Response::SchemaSnapshot {
                        rows: heap.scan()?,
                        checkpoint: self.domain_checkpoint()?,
                    })
                })
                .unwrap_or_else(request_error),
            Request::DomainSnapshot => self.domain_snapshot().unwrap_or_else(request_error),
            Request::AlterDomain {
                table,
                columns,
                checkpoint,
            } => match self.alter_domain(table, columns, &checkpoint) {
                Ok(()) => Response::Ok,
                Err(error) => request_error(error),
            },

            Request::DescribeTable { table } => {
                log_debug!(request, "describe_table table={}", table);
                let catalog = self.catalog.lock().unwrap();
                match catalog.describe(&table) {
                    Some(schema) => Response::Schema {
                        table,
                        schema_version: schema.schema_version,
                        columns: schema.columns.clone(),
                        row_count: schema.row_count,
                        indexes: index_wires(schema),
                        stats: stat_wires(schema),
                    },
                    None => {
                        let message = format!("describe_table {table}: unknown table: {table}");
                        log_warn!(request, "{}", message);
                        Response::Error { message }
                    }
                }
            }

            Request::CreateTable { table, columns } => {
                log_debug!(
                    request,
                    "create_table table={} cols={}",
                    table,
                    columns.len()
                );
                let exists = match self.table_exists(&table) {
                    Ok(exists) => exists,
                    Err(e) => {
                        return Response::Error {
                            message: format!("create_table {}: {}", table, e),
                        };
                    }
                };
                if exists {
                    return Response::Error {
                        message: format!("create_table {}: table already exists", table),
                    };
                }
                self.write_request(
                    "create_table",
                    WalOp::CreateTable {
                        table,
                        columns,
                        object_id: None,
                    },
                )
            }

            Request::DropTable { table } => {
                log_debug!(request, "drop_table table={}", table);
                let exists = match self.table_exists(&table) {
                    Ok(exists) => exists,
                    Err(e) => {
                        return Response::Error {
                            message: format!("drop_table {}: {}", table, e),
                        };
                    }
                };
                if !exists {
                    return Response::Error {
                        message: format!("drop_table {}: unknown table: {}", table, table),
                    };
                }
                self.write_request("drop_table", WalOp::DropTable { table })
            }

            Request::CreateIndex { table, column } => {
                log_debug!(request, "create_index table={} column={}", table, column);
                if let Err(e) = self.check_create_index(&table, &column) {
                    log_warn!(request, "create_index {}({}): {}", table, column, e);
                    return Response::Error {
                        message: format!("create_index {}({}): {}", table, column, e),
                    };
                }
                self.write_request("create_index", WalOp::CreateIndex { table, column })
            }

            Request::DropIndex { table, column } => {
                log_debug!(request, "drop_index table={} column={}", table, column);
                if let Err(e) = self.check_drop_index(&table, &column) {
                    log_warn!(request, "drop_index {}({}): {}", table, column, e);
                    return Response::Error {
                        message: format!("drop_index {}({}): {}", table, column, e),
                    };
                }
                self.write_request("drop_index", WalOp::DropIndex { table, column })
            }

            Request::DropColumn { table, column } => {
                log_debug!(request, "drop_column table={} column={}", table, column);
                match self.drop_column(&table, &column) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "drop_column {}({}): {}", table, column, e);
                        Response::Error {
                            message: format!("drop_column {}({}): {}", table, column, e),
                        }
                    }
                }
            }

            Request::Compact { table } => {
                log_debug!(request, "compact table={}", table);
                match self.compact_table(&table) {
                    Ok(()) => Response::Ok,
                    Err(e) => {
                        log_warn!(request, "compact {}: {}", table, e);
                        Response::Error {
                            message: format!("compact {}: {}", table, e),
                        }
                    }
                }
            }

            Request::ReplaceSchema {
                table,
                columns,
                rows,
                checkpoint,
            } => {
                if let Some(expected) = checkpoint {
                    match self.domain_checkpoint() {
                        Ok(current) if current == expected => {}
                        Ok(_) => {
                            return Response::Error {
                                message: "serialization_failure: schema snapshot changed".into(),
                            };
                        }
                        Err(error) => {
                            return Response::Error {
                                message: error.to_string(),
                            };
                        }
                    }
                }
                log_debug!(
                    request,
                    "replace_schema table={} cols={}",
                    table,
                    columns.len()
                );
                self.write_request(
                    "replace_schema",
                    WalOp::ReplaceSchema {
                        switch: None,
                        table,
                        columns,
                        rows,
                        schema_version: None,
                    },
                )
            }
        }
    }

    /// 读取业务及领域目录的完整结构
    pub(super) fn catalog_schemas(&self) -> Vec<TableSchemaWire> {
        let catalog = self.catalog.lock().unwrap();
        catalog
            .all_tables()
            .into_iter()
            .filter(|(name, _)| !blocked_table(name))
            .map(|(name, table)| schema_wire(catalog.database_id, name, table))
            .collect()
    }

    /// 只按名取来源表和嵌套领域，缺表由语义层报告
    fn query_schemas(&self, sources: Vec<String>) -> std::io::Result<Vec<TableSchemaWire>> {
        let catalog = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        let mut names = BTreeSet::new();
        for name in sources {
            if blocked_table(&name) || !names.insert(name.clone()) {
                continue;
            }
            if let Some(table) = catalog.describe(&name) {
                for column in &table.columns {
                    for (domain, _) in domain_layers(&column.ty) {
                        names.insert(format!("__system_domain_{domain}"));
                    }
                }
            }
        }
        Ok(names
            .into_iter()
            .filter_map(|name| {
                catalog
                    .describe(&name)
                    .map(|table| schema_wire(catalog.database_id, &name, table))
            })
            .collect())
    }

    /// 在库读门内返回同一提交点的数据与定义
    fn domain_snapshot(&self) -> std::io::Result<Response> {
        let schemas = self.catalog_schemas();
        let rows = schemas
            .iter()
            .map(|info| {
                self.with_existing_table(&info.table, |heap| heap.scan())
                    .map(|rows| (info.table.clone(), rows))
            })
            .collect::<std::io::Result<Vec<_>>>()?;
        Ok(Response::DomainSnapshot {
            schemas,
            rows,
            checkpoint: self.domain_checkpoint()?,
        })
    }

    /// 将库身份与提交点组成精确校验令牌
    pub(super) fn domain_checkpoint(&self) -> std::io::Result<String> {
        let database_id = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?
            .database_id;
        Ok(format!(
            "{}:{}",
            database_id,
            self.wal.read_checkpoint()?.unwrap_or(0)
        ))
    }

    /// 在库写门内复查快照并通过已有日志发布
    fn alter_domain(
        &self,
        table: String,
        columns: Vec<SchemaColumn>,
        checkpoint: &str,
    ) -> std::io::Result<()> {
        use std::io::Error;
        if self.domain_checkpoint()? != checkpoint {
            return Err(Error::other(
                "serialization_failure: domain snapshot changed",
            ));
        }
        if !table.starts_with("__system_domain_") {
            return Err(Error::other("ALTER DOMAIN requires a domain catalog"));
        }
        {
            let catalog = self
                .catalog
                .lock()
                .map_err(|_| Error::other("catalog lock poisoned"))?;
            let old = catalog
                .describe(&table)
                .ok_or_else(|| Error::other("unknown domain"))?;
            let base = old
                .columns
                .iter()
                .find(|c| c.name == "base")
                .ok_or_else(|| Error::other("invalid domain base"))?;
            let new = columns
                .iter()
                .find(|c| c.name == "base")
                .ok_or_else(|| Error::other("invalid domain base"))?;
            if base.ty != new.ty {
                return Err(Error::other("ALTER DOMAIN cannot change base type"));
            }
        }
        self.write_via_wal(WalOp::ReplaceSchema {
            switch: None,
            table,
            columns,
            rows: Vec::new(),
            schema_version: None,
        })
    }

    /// 列出业务表与授权服务用的三张系统表
    fn list_tables(&self) -> std::io::Result<Vec<String>> {
        let c = self
            .catalog
            .lock()
            .map_err(|_| std::io::Error::other("catalog lock poisoned"))?;
        Ok(c.table_names()
            .into_iter()
            .filter(|t| !blocked_table(t))
            .collect())
    }
}

/// 将目录中的表结构与稳定身份编码为快照结构
fn schema_wire(
    database_id: u64,
    name: &str,
    table: &crate::catalog::TableSchema,
) -> TableSchemaWire {
    TableSchemaWire {
        table: name.to_owned(),
        database_id,
        object_id: table.object_id,
        schema_version: table.schema_version,
        columns: table.columns.clone(),
        row_count: table.row_count,
        indexes: index_wires(table),
        stats: stat_wires(table),
    }
}

/// 一张表的索引定义转线上格式
fn index_wires(schema: &crate::catalog::TableSchema) -> Vec<IndexWire> {
    let mut out = vec![IndexWire {
        column: "id".to_string(),
    }];
    for i in &schema.indexes {
        if i.column != "id" {
            out.push(IndexWire {
                column: i.column.clone(),
            });
        }
    }
    out
}

/// 一张表的列统计 -> 线上格式
fn stat_wires(schema: &crate::catalog::TableSchema) -> Vec<ColumnStatWire> {
    schema
        .stats
        .iter()
        .map(|(name, s)| ColumnStatWire {
            name: name.clone(),
            distinct: s.distinct,
            capped: s.capped,
            lo: s.lo,
            hi: s.hi,
            hist: s.hist.clone(),
        })
        .collect()
}

/// 只读表页的请求可与其它读并发，其余独占
fn concurrent_read(req: &Request) -> bool {
    matches!(
        req,
        Request::DomainSnapshot
            | Request::SchemaSnapshot { .. }
            | Request::MvccPreview { .. }
            | Request::MvccRead { .. }
            | Request::MvccFinishRead { .. }
            | Request::DatabaseSnapshot { .. }
            | Request::Scan { .. }
            | Request::ValidateWrite { .. }
            | Request::ScanShard { .. }
            | Request::LookupByIndex { .. }
            | Request::RangeByIndex { .. }
    )
}
