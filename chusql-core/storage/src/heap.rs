use serde::Deserializer;
use serde::de::{IgnoredAny, MapAccess, Visitor};
use std::collections::HashSet;
use std::io;
use std::path::Path;

use crate::btree::DiskBTree;
use crate::page::PageId;
use crate::page::{Page, PageFile};
use crate::protocol::Row;

// 堆表：行按插入顺序进页，支持全表扫描、按索引取行、行级删除。

mod overflow;

pub const MAX_ROW_BYTES: usize = 1024 * 1024;
pub(crate) const DUPLICATE_ID: &str = "duplicate value on the id index";

const HEADER_SIZE: usize = 2;
const SLOT_SIZE: usize = 8;
const SLOT_DIR_START: usize = HEADER_SIZE;

/// 投影后按行和变长载荷限制快照传输
pub(crate) fn charge_row(budget: &mut Option<usize>, row: &Row) -> io::Result<()> {
    let Some(remaining) = budget else {
        return Ok(());
    };
    // 类型解码后仍由执行器按实际的逻辑值计量。
    let bytes = row.values().fold(32usize, |sum, value| {
        let extra = match value {
            serde_json::Value::Number(n) if !n.is_i64() => n.as_str().len(),
            serde_json::Value::String(text) => text.chars().count().saturating_mul(32),
            serde_json::Value::Array(_) | serde_json::Value::Object(_) => value.to_string().len(),
            _ => 0,
        };
        sum.saturating_add(80).saturating_add(extra)
    });
    *remaining = remaining
        .checked_sub(bytes)
        .ok_or_else(|| io::Error::other("query_memory_limit: snapshot"))?;
    Ok(())
}

/// 未选字段只校验并跳过，不分配值。
fn decode_row(
    bytes: &[u8],
    columns: Option<&[String]>,
    hidden: &HashSet<String>,
) -> io::Result<Row> {
    struct RowVisitor<'a>(Option<&'a [String]>, &'a HashSet<String>);
    impl<'de> Visitor<'de> for RowVisitor<'_> {
        type Value = Row;
        /// 说明期望的输入形态
        fn expecting(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
            f.write_str("a row object")
        }
        /// 逐字段解出一行
        fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Row, M::Error> {
            let mut row = Row::new();
            while let Some(key) = map.next_key::<String>()? {
                if !self.1.contains(&key) && self.0.is_none_or(|cols| cols.contains(&key)) {
                    row.insert(key, map.next_value()?);
                } else {
                    map.next_value::<IgnoredAny>()?;
                }
            }
            Ok(row)
        }
    }
    let mut decoder = serde_json::Deserializer::from_slice(bytes);
    let row = decoder
        .deserialize_map(RowVisitor(columns, hidden))
        .map_err(io::Error::other)?;
    decoder.end().map_err(io::Error::other)?;
    Ok(row)
}

/// 读一个小端 u16
fn read_u16(buf: &[u8], off: usize) -> u16 {
    u16::from_le_bytes([buf[off], buf[off + 1]])
}

/// 写一个小端 u16
fn write_u16(buf: &mut [u8], off: usize, v: u16) {
    buf[off..off + 2].copy_from_slice(&v.to_le_bytes());
}

/// 读一个小端 u32
fn read_u32(buf: &[u8], off: usize) -> u32 {
    u32::from_le_bytes([buf[off], buf[off + 1], buf[off + 2], buf[off + 3]])
}

/// 写一个小端 u32
fn write_u32(buf: &mut [u8], off: usize, v: u32) {
    buf[off..off + 4].copy_from_slice(&v.to_le_bytes());
}

/// (页号, 槽位号) 打包成 u64
fn pack_position(page_id: PageId, slot: u16) -> u64 {
    (page_id << 16) | (slot as u64)
}

/// 从 u64 解回 (页号, 槽位号)
fn unpack_position(v: u64) -> (PageId, u16) {
    (v >> 16, (v & 0xFFFF) as u16)
}

/// 数值里取整数，整值浮点折成整数
pub(crate) fn scalar_int(v: &serde_json::Value) -> Option<i64> {
    v.as_number().and_then(crate::decimal::integer)
}

/// 取行里某一列的整数值（不是整数就没有）
fn row_int(row: &Row, column: &str) -> Option<i64> {
    row.get(column).and_then(scalar_int)
}

/// i64 键 → 8 字节大端（保序，负数也在前）
pub(crate) fn key_of(value: i64) -> [u8; 8] {
    (value as u64 ^ (1u64 << 63)).to_be_bytes()
}

/// JSON 值 → 索引键字节（与写索引时同一套编码）
fn value_key(v: &serde_json::Value) -> Option<Vec<u8>> {
    match v {
        serde_json::Value::Number(_) => scalar_int(v).map(|k| key_of(k).to_vec()),
        serde_json::Value::String(s) => Some(s.as_bytes().to_vec()),
        serde_json::Value::Bool(b) => Some(vec![u8::from(*b)]),
        serde_json::Value::Object(_) => enum_rank(v).map(|rank| key_of(rank).to_vec()),
        _ => None,
    }
}

/// 以索引编码统一比较当前行和历史行
pub(crate) struct KeyRange<'a> {
    column: &'a str,
    lo: Option<(Vec<u8>, bool)>,
    hi: Option<(Vec<u8>, bool)>,
}

impl<'a> KeyRange<'a> {
    /// 将查询两端各编码一次
    pub(crate) fn new(
        column: &'a str,
        lo: Option<(&serde_json::Value, bool)>,
        hi: Option<(&serde_json::Value, bool)>,
    ) -> Self {
        let encode = |(v, inclusive)| value_key(v).map(|k| (k, inclusive));
        Self {
            column,
            lo: lo.and_then(encode),
            hi: hi.and_then(encode),
        }
    }

    /// 排除开区间端点和越界键
    fn contains(&self, key: &[u8]) -> bool {
        self.lo
            .as_ref()
            .is_none_or(|(k, closed)| key > k.as_slice() || *closed && key == k)
            && self
                .hi
                .as_ref()
                .is_none_or(|(k, closed)| key < k.as_slice() || *closed && key == k)
    }

    /// 空值不匹配任何比较
    pub(crate) fn matches(&self, row: &Row) -> bool {
        row_key(row, self.column).is_some_and(|key| self.contains(&key))
    }
}

/// 从有效枚举值取得声明序号
pub(crate) fn enum_rank(value: &serde_json::Value) -> Option<i64> {
    let fields = value.as_object()?;
    if fields.len() != 1 {
        return None;
    }
    let payload = fields.get("__chusql_enum_v1")?.as_array()?;
    if payload.len() != 3 || payload[0].as_str()?.is_empty() {
        return None;
    }
    let mut seen = HashSet::new();
    let labels = payload[1].as_array()?;
    for value in labels {
        let label = value.as_str()?;
        if label.len() > 63 || label.contains('\0') || !seen.insert(label) {
            return None;
        }
    }
    let label = payload[2].as_str()?;
    let rank = labels
        .iter()
        .position(|value| value.as_str() == Some(label))?;
    i64::try_from(rank).ok()
}

/// 取行里某一列的索引键；NULL 与缺列不入索引
pub(crate) fn row_key(row: &Row, column: &str) -> Option<Vec<u8>> {
    row.get(column).and_then(value_key)
}

/// 按实际键编码校验一列的索引容量
pub(crate) fn check_index_key(
    row: &Row,
    column: &str,
    config: &crate::config::Config,
) -> io::Result<()> {
    if let Some(key) = row_key(row, column) {
        let physical = crate::btree::key_limit(config.page_size, config.btree_order);
        DiskBTree::check_key(&key, physical.min(config.max_key_bytes))?;
    } else if column != "id"
        && row
            .get(column)
            .is_some_and(|v| v.is_object() || v.is_array())
    {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "unsupported composite index key",
        ));
    }
    Ok(())
}

pub struct HeapPage;

impl HeapPage {
    /// 这一页有几个槽位
    pub fn slot_count(page: &Page) -> u16 {
        read_u16(&page.data, 0)
    }

    /// 改写槽位数量
    fn set_slot_count(page: &mut Page, v: u16) {
        write_u16(&mut page.data, 0, v);
    }

    /// 空闲空间下界
    fn free_start(page: &Page) -> usize {
        SLOT_DIR_START + (Self::slot_count(page) as usize) * SLOT_SIZE
    }

    /// 空闲空间上界
    fn free_end(page: &Page) -> usize {
        let n = Self::slot_count(page);
        let mut min_off = page.data.len() as u32;
        for i in 0..n as usize {
            let slot_off = SLOT_DIR_START + i * SLOT_SIZE;
            let off = read_u32(&page.data, slot_off);
            let len = read_u32(&page.data, slot_off + 4);
            if len > 0 && off < min_off {
                min_off = off;
            }
        }
        min_off as usize
    }

    /// 试插一行，放不下返回 None
    pub fn insert_tuple(page: &mut Page, tuple: &[u8]) -> Option<u16> {
        let n = Self::slot_count(page);
        let free_start = Self::free_start(page);
        let free_end = Self::free_end(page);

        if free_start + SLOT_SIZE + tuple.len() > free_end {
            return None;
        }

        let tuple_off = free_end - tuple.len();
        page.data[tuple_off..tuple_off + tuple.len()].copy_from_slice(tuple);

        let slot_off = SLOT_DIR_START + (n as usize) * SLOT_SIZE;
        write_u32(&mut page.data, slot_off, tuple_off as u32);
        write_u32(&mut page.data, slot_off + 4, tuple.len() as u32);
        Self::set_slot_count(page, n + 1);

        Some(n)
    }

    /// 删掉一个槽位，只把长度置 0
    pub fn delete_tuple(page: &mut Page, slot: u16) -> bool {
        let n = Self::slot_count(page);
        if slot >= n {
            return false;
        }
        let slot_off = SLOT_DIR_START + (slot as usize) * SLOT_SIZE;
        if read_u32(&page.data, slot_off + 4) == 0 {
            return false;
        }
        write_u32(&mut page.data, slot_off + 4, 0);
        true
    }

    /// 读槽位里的行字节
    pub fn get_tuple(page: &Page, slot: u16) -> Option<Vec<u8>> {
        Self::tuple_bytes(page, slot)
            .ok()
            .flatten()
            .map(<[u8]>::to_vec)
    }

    /// 借用槽位里的行字节
    fn tuple_bytes(page: &Page, slot: u16) -> io::Result<Option<&[u8]>> {
        let n = Self::slot_count(page);
        if slot >= n {
            return Ok(None);
        }
        let start = Self::free_start(page);
        if start > page.data.len() {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "invalid heap slot count",
            ));
        }
        let slot_off = SLOT_DIR_START + (slot as usize) * SLOT_SIZE;
        let off = read_u32(&page.data, slot_off) as usize;
        let len = read_u32(&page.data, slot_off + 4) as usize;
        if len == 0 {
            return Ok(None);
        }
        if off < start || off > page.data.len() || len > page.data.len() - off {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "invalid heap slot",
            ));
        }
        Ok(Some(&page.data[off..off + len]))
    }

    /// 所有槽位号
    pub fn iter_slots(page: &Page) -> Vec<u16> {
        (0..Self::slot_count(page)).collect()
    }

    /// 页内死空间字节数：行区里除活行以外的部分
    pub fn dead_bytes(page: &Page) -> usize {
        let n = Self::slot_count(page);
        let mut live = 0;
        for i in 0..n as usize {
            let slot_off = SLOT_DIR_START + i * SLOT_SIZE;
            live += read_u32(&page.data, slot_off + 4) as usize;
        }
        (page.data.len() - Self::free_end(page)).saturating_sub(live)
    }

    /// 页内整理：活行挪到页尾，槽位号不动，返回回收字节数
    pub fn compact_page(page: &mut Page) -> usize {
        let reclaimed = Self::dead_bytes(page);
        if reclaimed == 0 {
            return 0;
        }

        let n = Self::slot_count(page);
        let mut live: Vec<(usize, Vec<u8>)> = Vec::new();
        for i in 0..n as usize {
            let slot_off = SLOT_DIR_START + i * SLOT_SIZE;
            let off = read_u32(&page.data, slot_off) as usize;
            let len = read_u32(&page.data, slot_off + 4) as usize;
            if len > 0 {
                live.push((i, page.data[off..off + len].to_vec()));
            } else {
                write_u32(&mut page.data, slot_off, 0);
            }
        }

        let mut end = page.data.len();
        for (i, bytes) in live {
            end -= bytes.len();
            page.data[end..end + bytes.len()].copy_from_slice(&bytes);
            write_u32(&mut page.data, SLOT_DIR_START + i * SLOT_SIZE, end as u32);
        }
        reclaimed
    }

    /// 死空间超过四分之一就整理这一页
    pub fn compact_if_fragmented(page: &mut Page) -> usize {
        if Self::dead_bytes(page) * 4 >= page.data.len() {
            Self::compact_page(page)
        } else {
            0
        }
    }
}

struct NamedIndex {
    column: String,
    tree: DiskBTree,
}

pub struct HeapTable {
    hidden_columns: HashSet<String>,
    file: PageFile,
    overflow: overflow::Overflow,
    indexes: Vec<NamedIndex>,
}

impl HeapTable {
    /// 打开表（不带索引）
    pub fn open<P: AsRef<Path>>(path: P, page_size: usize, pool_size: usize) -> io::Result<Self> {
        let mut file = PageFile::with_options(path, page_size, pool_size)?;
        file.check_heap_extent()?;
        Ok(HeapTable {
            hidden_columns: HashSet::new(),
            file,
            overflow: overflow::Overflow::default(),
            indexes: Vec::new(),
        })
    }

    /// 打开表并挂上 id 列索引
    pub fn open_indexed<P: AsRef<Path>, Q: AsRef<Path>>(
        path: P,
        index_path: Q,
        page_size: usize,
        btree_order: usize,
        pool_size: usize,
    ) -> io::Result<Self> {
        Self::open_with_indexes(
            path,
            &[("id".to_string(), index_path.as_ref().to_path_buf())],
            page_size,
            btree_order,
            pool_size,
        )
    }

    /// 打开表并挂上多组索引
    pub fn open_with_indexes<P: AsRef<Path>>(
        path: P,
        indexes: &[(String, std::path::PathBuf)],
        page_size: usize,
        btree_order: usize,
        pool_size: usize,
    ) -> io::Result<Self> {
        let mut t = Self::open(path, page_size, pool_size)?;
        let mut filled = false;
        for (col, p) in indexes {
            match t.attach_index(col, p, page_size, btree_order, pool_size) {
                Ok(()) => {}
                Err(err) if err.kind() == io::ErrorKind::InvalidData => {
                    // 格式不兼容（例如上一版落的索引文件）：删掉重开
                    crate::page_wal::remove(p)?;
                    t.attach_index(col, p, page_size, btree_order, pool_size)?;
                }
                Err(err) => return Err(err),
            }
            // 空索引（新文件、被截断、强杀留下）都按堆数据补齐
            if t.index_empty(col)? {
                t.fill_index(col)?;
                filled = true;
            }
        }
        if filled {
            t.flush()?;
        }
        Ok(t)
    }

    /// 挂上一棵索引树，不填数据
    fn attach_index<P: AsRef<Path>>(
        &mut self,
        column: &str,
        path: P,
        page_size: usize,
        btree_order: usize,
        pool_size: usize,
    ) -> io::Result<()> {
        let tree = DiskBTree::open(path, page_size, btree_order, pool_size)?;
        self.indexes.push(NamedIndex {
            column: column.to_string(),
            tree,
        });
        Ok(())
    }

    /// 这一列有索引吗
    pub fn has_index(&self, column: &str) -> bool {
        self.indexes.iter().any(|i| i.column == column)
    }

    /// 建索引：id 列必须唯一，其余列可重复
    pub fn build_index(
        &mut self,
        column: &str,
        path: &Path,
        page_size: usize,
        btree_order: usize,
        pool_size: usize,
    ) -> io::Result<()> {
        if self.has_index(column) {
            return Err(io::Error::new(
                io::ErrorKind::AlreadyExists,
                format!("index on column \"{}\" already exists", column),
            ));
        }

        let mut seen: HashSet<Vec<u8>> = HashSet::new();
        let mut entries: Vec<(Vec<u8>, u64)> = Vec::new();
        for (page_id, slot, r) in self.scan_with_positions()? {
            let Some(k) = row_key(&r, column) else {
                continue;
            };
            DiskBTree::check_key(&k, crate::btree::key_limit(page_size, btree_order))?;
            // 行身份索引仍然唯一；其余列允许重复值
            if column == "id" && !seen.insert(k.clone()) {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidInput,
                    format!("column \"{}\" has duplicate values", column),
                ));
            }
            entries.push((k, pack_position(page_id, slot)));
        }

        self.attach_index(column, path, page_size, btree_order, pool_size)?;
        let i = self.indexes.len() - 1;
        self.indexes[i].tree.clear()?;
        for (k, pos) in entries {
            self.indexes[i].tree.insert(&k, pos)?;
        }
        Ok(())
    }

    /// 这一列的索引是空的吗
    fn index_empty(&mut self, column: &str) -> io::Result<bool> {
        match self.indexes.iter_mut().find(|i| i.column == column) {
            Some(idx) => idx.tree.is_empty(),
            None => Ok(false),
        }
    }

    /// 按堆里的行把某一列索引补齐
    fn fill_index(&mut self, column: &str) -> io::Result<()> {
        let rows = self.scan_with_positions()?;
        let Some(i) = self.indexes.iter().position(|idx| idx.column == column) else {
            return Ok(());
        };
        for (page_id, slot, row) in rows {
            if let Some(k) = row_key(&row, column) {
                self.indexes[i]
                    .tree
                    .insert(&k, pack_position(page_id, slot))?;
            }
        }
        Ok(())
    }

    /// 摘掉一个索引（不删文件）
    pub fn detach_index(&mut self, column: &str) -> bool {
        match self.indexes.iter().position(|i| i.column == column) {
            None => false,
            Some(i) => {
                self.indexes.remove(i);
                true
            }
        }
    }

    /// 设置隐藏列集合
    pub fn set_hidden_columns(&mut self, columns: HashSet<String>) {
        self.hidden_columns = columns;
    }

    /// 隐藏一列并摘掉它的索引
    pub fn hide_column(&mut self, column: &str) {
        self.detach_index(column);
        self.hidden_columns.insert(column.to_string());
    }

    /// 插入一行，并顺手写各索引
    pub fn insert_row(&mut self, row: &Row) -> io::Result<()> {
        self.insert_row_returning_position(row).map(|_| ())
    }

    /// 插入一行并返回它的位置
    pub fn insert_row_returning_position(&mut self, row: &Row) -> io::Result<(PageId, u16)> {
        let mut pending: Vec<(usize, Vec<u8>)> = Vec::new();
        for (i, idx) in self.indexes.iter_mut().enumerate() {
            let Some(k) = row_key(row, &idx.column) else {
                continue;
            };
            idx.tree.validate_key(&k)?;
            if idx.column == "id" && idx.tree.get(&k)?.is_some() {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidInput,
                    DUPLICATE_ID.to_string(),
                ));
            }
            pending.push((i, k));
        }

        let (page_id, slot) = self.insert_returning_position(row)?;
        let pos = pack_position(page_id, slot);
        for (i, k) in pending {
            self.indexes[i].tree.insert(&k, pos)?;
        }
        Ok((page_id, slot))
    }

    /// 批量插入，落盘由调用方负责
    pub fn insert_rows(&mut self, rows: &[Row]) -> io::Result<()> {
        for r in rows {
            self.insert_row(r)?;
        }
        Ok(())
    }

    /// 写日志前按配置校验行长，重放不受新配置影响
    pub(crate) fn check_row(row: &Row, config: &crate::config::Config) -> io::Result<()> {
        let bytes = Self::encode_row(row, config.page_size)?;
        if !config.overflow && HEADER_SIZE + SLOT_SIZE + bytes.len() > config.page_size {
            return Err(io::Error::other(format!(
                "tuple too large: {} bytes",
                bytes.len()
            )));
        }
        Ok(())
    }

    /// 编码整行并限定溢出链的最大长度
    pub fn encode_row(row: &Row, page_size: usize) -> io::Result<Vec<u8>> {
        let tuple = serde_json::to_vec(row).map_err(io::Error::other)?;

        if tuple.len() > MAX_ROW_BYTES || page_size < 64 {
            return Err(io::Error::other(format!(
                "tuple too large: {} bytes",
                tuple.len()
            )));
        }
        Ok(tuple)
    }

    /// 插入一行，只进堆表、不碰索引
    fn insert_returning_position(&mut self, row: &Row) -> io::Result<(PageId, u16)> {
        let tuple = Self::encode_row(row, self.file.page_size())?;
        if HEADER_SIZE + SLOT_SIZE + tuple.len() > self.file.page_size() {
            return Ok((self.overflow.write(&mut self.file, &tuple)?, 0));
        }
        let n = self.file.num_pages()?;
        if n > 0 {
            let last_id = n - 1;
            let mut slot = None;
            self.file.update_page(last_id, |p| {
                if overflow::reserved(p) {
                    return;
                }
                HeapPage::compact_page(p);
                slot = HeapPage::insert_tuple(p, &tuple);
            })?;
            if let Some(s) = slot {
                return Ok((last_id, s));
            }
        }

        let mut p = self.file.append_page()?;
        let page_id = p.id;
        let slot = HeapPage::insert_tuple(&mut p, &tuple).expect("pre-checked fits");
        self.file.write_page(&p)?;
        Ok((page_id, slot))
    }

    /// 读取身份索引中同键行数供提交预检
    pub(crate) fn id_key_count(&mut self, key: &[u8]) -> io::Result<usize> {
        let index = self
            .indexes
            .iter_mut()
            .find(|index| index.column == "id")
            .ok_or_else(|| io::Error::other("missing id index"))?;
        Ok(index.tree.get_all(key)?.len())
    }

    /// 按 `id` 取一行
    pub fn get_by_key(&mut self, key: i64) -> io::Result<Option<Row>> {
        self.get_by_column_key("id", key)
    }

    /// 按某一列的整数索引取一行
    pub fn get_by_column_key(&mut self, column: &str, key: i64) -> io::Result<Option<Row>> {
        self.get_by_bytes(column, &key_of(key))
    }

    /// 按某一列的字符串索引取一行
    pub fn get_by_string_key(&mut self, column: &str, key: &str) -> io::Result<Option<Row>> {
        self.get_by_bytes(column, key.as_bytes())
    }

    /// 按某一列的整数索引取全部行
    pub fn get_all_by_column_key(&mut self, column: &str, key: i64) -> io::Result<Vec<Row>> {
        self.get_all_by_bytes(column, &key_of(key))
    }

    /// 按某一列的字符串索引取全部行
    pub fn get_all_by_string_key(&mut self, column: &str, key: &str) -> io::Result<Vec<Row>> {
        self.get_all_by_bytes(column, key.as_bytes())
    }

    /// 按索引键的字节取第一行
    fn get_by_bytes(&mut self, column: &str, key: &[u8]) -> io::Result<Option<Row>> {
        Ok(self.get_all_by_bytes(column, key)?.into_iter().next())
    }

    /// 按索引键的字节取全部行（重复值都给出来）
    fn get_all_by_bytes(&mut self, column: &str, key: &[u8]) -> io::Result<Vec<Row>> {
        let Some(idx) = self.indexes.iter_mut().find(|i| i.column == column) else {
            return Ok(Vec::new());
        };
        let positions = idx.tree.get_all(key)?;
        let mut rows = Vec::new();
        for pos in positions {
            let (page_id, slot) = unpack_position(pos);
            if let Some(row) = self.read_at(page_id, slot)? {
                rows.push(row);
            }
        }
        Ok(rows)
    }

    /// 按索引做范围扫描；没索引返回 None
    pub fn scan_range(
        &mut self,
        column: &str,
        lo: Option<(&serde_json::Value, bool)>,
        hi: Option<(&serde_json::Value, bool)>,
    ) -> io::Result<Option<Vec<Row>>> {
        self.index_rows(&KeyRange::new(column, lo, hi), None, None)
    }

    /// 当前快照按堆顺序取候选，宽范围交给内存版本扫描
    pub(crate) fn snapshot_rows(
        &mut self,
        range: Option<&KeyRange<'_>>,
        limit: usize,
        columns: Option<&[String]>,
        budget: Option<usize>,
    ) -> io::Result<Option<Vec<Row>>> {
        if limit == 0 {
            return Ok(Some(Vec::new()));
        }
        if let Some(range) = range {
            return self.index_rows(range, Some(limit), columns);
        }
        let rows = self.scan_pages_with_positions(columns, 0, PageId::MAX, limit, budget)?;
        Ok(Some(rows.into_iter().map(|(_, _, row)| row).collect()))
    }

    /// 快照先恢复堆顺序再截断，普通范围接口保留键序
    fn index_rows(
        &mut self,
        range: &KeyRange<'_>,
        snapshot_limit: Option<usize>,
        columns: Option<&[String]>,
    ) -> io::Result<Option<Vec<Row>>> {
        let Some(idx) = self
            .indexes
            .iter_mut()
            .find(|idx| idx.column == range.column)
        else {
            return Ok(None);
        };
        // 多取一项识别宽范围，避免逐行随机回表。
        const MAX_CANDIDATES: usize = 512;
        let mut pairs = idx.tree.scan_up_to(
            range.lo.as_ref().map(|(k, _)| k.as_slice()),
            range.hi.as_ref().map(|(k, _)| k.as_slice()),
            if snapshot_limit.is_some() {
                MAX_CANDIDATES + 1
            } else {
                usize::MAX
            },
        )?;
        if snapshot_limit.is_some() {
            if pairs.len() > MAX_CANDIDATES {
                return Ok(None);
            }
            pairs.sort_unstable_by_key(|(_, pos)| *pos);
        }
        let mut rows = Vec::new();
        for (key, pos) in pairs {
            if range.contains(&key) {
                let (page_id, slot) = unpack_position(pos);
                if let Some(row) = self.read_at_columns(page_id, slot, columns)? {
                    rows.push(row);
                    if Some(rows.len()) == snapshot_limit {
                        break;
                    }
                }
            }
        }
        Ok(Some(rows))
    }

    /// 按位置读一行
    pub fn read_at(&mut self, page_id: PageId, slot: u16) -> io::Result<Option<Row>> {
        self.read_at_columns(page_id, slot, None)
    }

    /// 按位置只解码请求列
    fn read_at_columns(
        &mut self,
        page_id: PageId,
        slot: u16,
        columns: Option<&[String]>,
    ) -> io::Result<Option<Row>> {
        self.read_record(page_id, slot, columns).map(|(row, _)| row)
    }

    /// 同时返回删除时需要回收的整条页链
    fn read_record(
        &mut self,
        page_id: PageId,
        slot: u16,
        columns: Option<&[String]>,
    ) -> io::Result<(Option<Row>, Vec<PageId>)> {
        let hidden = &self.hidden_columns;
        let inline = self.file.with_page(page_id, |p| -> io::Result<_> {
            if slot == 0 && overflow::is_head(p) {
                return Ok(None);
            }
            Ok(Some(
                HeapPage::tuple_bytes(p, slot)?
                    .map(|bytes| decode_row(bytes, columns, hidden))
                    .transpose()?,
            ))
        })??;
        if let Some(row) = inline {
            return Ok((row, Vec::new()));
        }
        let (bytes, pages) = overflow::read(&mut self.file, page_id)?;
        Ok((Some(decode_row(&bytes, columns, hidden)?), pages))
    }

    /// 按位置删一行并返回它
    pub fn delete_at(&mut self, page_id: PageId, slot: u16) -> io::Result<Option<Row>> {
        let (row, pages) = self.read_record(page_id, slot, None)?;
        if let Some(r) = &row {
            if pages.is_empty() {
                self.file.update_page(page_id, |p| {
                    HeapPage::delete_tuple(p, slot);
                    HeapPage::compact_if_fragmented(p);
                })?;
            } else {
                self.overflow.release(&mut self.file, &pages)?;
            }
            let pos = pack_position(page_id, slot);
            for idx in &mut self.indexes {
                if let Some(k) = row_key(r, &idx.column) {
                    idx.tree.delete(&k, pos)?;
                }
            }
        }
        Ok(row)
    }

    /// 按 id 批量删行，返回删掉的行
    pub fn delete_by_keys(&mut self, keys: &[i64]) -> io::Result<Vec<Row>> {
        let mut positions: Vec<(PageId, u16)> = Vec::new();

        if let Some(idx) = self.indexes.iter_mut().find(|i| i.column == "id") {
            for &k in keys {
                let pos = idx.tree.get(&key_of(k))?;
                if let Some(p) = pos {
                    positions.push(unpack_position(p));
                }
            }
        } else {
            let mut wanted: Vec<i64> = keys.to_vec();
            wanted.sort_unstable();
            for (page_id, slot, r) in self.scan_with_positions()? {
                if row_int(&r, "id").is_some_and(|k| wanted.binary_search(&k).is_ok()) {
                    positions.push((page_id, slot));
                }
            }
        }

        let mut deleted: Vec<Row> = Vec::new();
        for (page_id, slot) in positions {
            if let Some(r) = self.delete_at(page_id, slot)? {
                deleted.push(r);
            }
        }
        Ok(deleted)
    }

    /// 全表扫描
    pub fn scan(&mut self) -> io::Result<Vec<Row>> {
        self.scan_columns(None)
    }

    /// 全表扫描，只解码指定列
    pub fn scan_columns(&mut self, columns: Option<&[String]>) -> io::Result<Vec<Row>> {
        Ok(self
            .scan_projected_with_positions(columns)?
            .into_iter()
            .map(|(_, _, r)| r)
            .collect())
    }

    /// 全表扫描，同时给出每行的位置（建索引用）
    pub fn scan_with_positions(&mut self) -> io::Result<Vec<(PageId, u16, Row)>> {
        self.scan_projected_with_positions(None)
    }

    /// 分片扫描，只取 [from, to) 页区间内的行
    pub fn scan_columns_pages(
        &mut self,
        columns: Option<&[String]>,
        from: PageId,
        to: PageId,
        budget: Option<usize>,
    ) -> io::Result<Vec<Row>> {
        Ok(self
            .scan_pages_with_positions(columns, from, to, usize::MAX, budget)?
            .into_iter()
            .map(|(_, _, r)| r)
            .collect())
    }

    /// 当前页数
    pub fn num_pages(&mut self) -> io::Result<u64> {
        self.file.num_pages()
    }

    /// 全表扫描，带位置与列投影
    fn scan_projected_with_positions(
        &mut self,
        columns: Option<&[String]>,
    ) -> io::Result<Vec<(PageId, u16, Row)>> {
        let n = self.file.num_pages()?;
        self.scan_pages_with_positions(columns, 0, n, usize::MAX, None)
    }

    /// 扫描 [from, to) 页区间，带位置与列投影
    fn scan_pages_with_positions(
        &mut self,
        columns: Option<&[String]>,
        from: PageId,
        to: PageId,
        limit: usize,
        mut budget: Option<usize>,
    ) -> io::Result<Vec<(PageId, u16, Row)>> {
        let n = self.file.num_pages()?;
        let mut out = Vec::new();
        let hidden = &self.hidden_columns;
        for i in from..to.min(n) {
            let overflow = self.file.with_page(i, |p| -> io::Result<bool> {
                if overflow::is_head(p) {
                    return Ok(true);
                }
                for slot in 0..HeapPage::slot_count(p) {
                    if let Some(bytes) = HeapPage::tuple_bytes(p, slot)? {
                        let row = decode_row(bytes, columns, hidden)?;
                        charge_row(&mut budget, &row)?;
                        out.push((i, slot, row));
                        if out.len() == limit {
                            break;
                        }
                    }
                }
                Ok(false)
            })??;
            if overflow {
                let (bytes, _) = overflow::read(&mut self.file, i)?;
                let row = decode_row(&bytes, columns, hidden)?;
                charge_row(&mut budget, &row)?;
                out.push((i, 0, row));
            }
            if out.len() == limit {
                break;
            }
        }
        Ok(out)
    }

    /// 整表改写并重建所有索引
    pub fn replace_all(&mut self, rows: &[Row]) -> io::Result<()> {
        for row in rows {
            Self::encode_row(row, self.file.page_size())?;
            for index in &self.indexes {
                if let Some(key) = row_key(row, &index.column) {
                    index.tree.validate_key(&key)?;
                }
            }
        }
        self.file.truncate()?;
        self.overflow = overflow::Overflow::default();
        for idx in &mut self.indexes {
            idx.tree.clear()?;
        }
        for r in rows {
            let (page_id, slot) = self.insert_returning_position(r)?;
            let pos = pack_position(page_id, slot);
            for idx in &mut self.indexes {
                if let Some(k) = row_key(r, &idx.column) {
                    idx.tree.insert(&k, pos)?;
                }
            }
        }
        Ok(())
    }

    /// 同时标记堆页与索引页的提交点
    pub(crate) fn set_lsn(&mut self, lsn: u64) {
        self.file.set_lsn(lsn);
        for index in &mut self.indexes {
            index.tree.set_lsn(lsn);
        }
    }

    /// 把脏页写回（索引也一起）
    pub fn flush(&mut self) -> io::Result<()> {
        for idx in &mut self.indexes {
            idx.tree.flush()?;
        }
        self.file.flush()
    }

    /// 整理整张表的页内碎片，返回回收字节数
    pub fn compact_pages(&mut self) -> io::Result<usize> {
        let n = self.file.num_pages()?;
        let mut reclaimed = 0;
        for i in 0..n {
            if self.file.with_page(i, HeapPage::dead_bytes)? == 0 {
                continue;
            }
            reclaimed += self.file.update_page(i, HeapPage::compact_page)?;
        }
        Ok(reclaimed)
    }

    /// 当前缓存页数
    pub fn cached_pages(&self) -> usize {
        self.file.cached_pages()
    }
    /// 命中次数
    pub fn hits(&self) -> u64 {
        self.file.hits()
    }
    /// 未命中次数
    pub fn misses(&self) -> u64 {
        self.file.misses()
    }
    /// 命中率
    pub fn hit_rate(&self) -> f64 {
        self.file.hit_rate()
    }
}
