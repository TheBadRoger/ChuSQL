use super::{HEADER_SIZE, HeapPage, MAX_ROW_BYTES, SLOT_SIZE, read_u32, write_u32};
use crate::page::{Page, PageFile, PageId};
use std::collections::BTreeSet;
use std::io;

// 长行的首槽占满整页，续页没有槽位。先写续页，最后在表尾发布首槽，保留扫描顺序。

const HEAD: &[u8] = b"\0OV1";
const PART: &[u8] = b"\0\0OVP1";
const FREE: &[u8] = b"\0\0OVF1";
const END: u64 = u64::MAX;
const START: usize = HEADER_SIZE + SLOT_SIZE;
// 首槽含标记、总长度、下一页、整行校验和。续页含标记、下一页、所属首页。
const PREFIX: usize = START + 24;
const DATA: usize = 22;

/// 识别占用首槽的长行
pub(super) fn is_head(page: &Page) -> bool {
    page.data.get(START..START + HEAD.len()) == Some(HEAD)
        && HeapPage::slot_count(page) == 1
        && read_u32(&page.data, HEADER_SIZE) as usize == START
}

/// 续页和已回收页不能接收普通槽位
pub(super) fn reserved(page: &Page) -> bool {
    page.data.starts_with(PART) || page.data.starts_with(FREE)
}

/// 读经过页大小检查的八字节字段
fn number(data: &[u8], offset: usize) -> u64 {
    u64::from_le_bytes(data[offset..offset + 8].try_into().expect("fixed field"))
}

/// 返回明确的损坏错误
fn invalid() -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, "invalid heap overflow chain")
}

/// 限定长度并逐页核对归属、终点和内容
pub(super) fn read(file: &mut PageFile, id: PageId) -> io::Result<(Vec<u8>, Vec<PageId>)> {
    let head = file.read_page(id)?;
    if head.data.len() <= PREFIX
        || read_u32(&head.data, HEADER_SIZE + 4) as usize != head.data.len() - START
    {
        return Err(invalid());
    }
    let len = read_u32(&head.data, START + 4) as usize;
    if len <= head.data.len() - START || len > MAX_ROW_BYTES {
        return Err(invalid());
    }
    let mut bytes = Vec::with_capacity(len);
    bytes.extend_from_slice(&head.data[PREFIX..]);
    let mut pages = vec![id];
    let mut next = number(&head.data, START + 8);
    while bytes.len() < len {
        if next >= id {
            return Err(invalid());
        }
        pages.push(next);
        next = file.with_page(next, |page| {
            if !page.data.starts_with(PART) || number(&page.data, 14) != id {
                return Err(invalid());
            }
            let count = (len - bytes.len()).min(page.data.len() - DATA);
            bytes.extend_from_slice(&page.data[DATA..DATA + count]);
            Ok(number(&page.data, 6))
        })??;
    }
    if next != END || crate::page_wal::checksum(&bytes) != number(&head.data, START + 16) {
        return Err(invalid());
    }
    Ok((bytes, pages))
}

#[derive(Default)]
pub(super) struct Overflow {
    free: BTreeSet<PageId>,
    loaded: bool,
}

impl Overflow {
    /// 首次溢出写入时查找上次关闭前释放的页
    fn load(&mut self, file: &mut PageFile, count: u64) -> io::Result<()> {
        if !self.loaded {
            for id in 0..count {
                if file.with_page(id, |p| p.data.starts_with(FREE))? {
                    self.free.insert(id);
                }
            }
            self.loaded = true;
        }
        Ok(())
    }

    /// 优先复用空页，首页始终位于有效行之后
    pub(super) fn write(&mut self, file: &mut PageFile, bytes: &[u8]) -> io::Result<PageId> {
        let size = file.page_size();
        let count = file.num_pages()?;
        self.load(file, count)?;
        let (prefix, tail) = bytes.split_at(size - PREFIX);
        let chunks = tail.chunks(size - DATA);
        let mut end = count;
        let mut parts = Vec::with_capacity(chunks.len());
        for _ in 0..chunks.len() {
            parts.push(self.free.pop_first().unwrap_or_else(|| {
                let id = end;
                end += 1;
                id
            }));
        }
        let id = if end > 0 && self.free.remove(&(end - 1)) {
            end - 1
        } else {
            end
        };
        for (i, chunk) in chunks.enumerate() {
            let mut page = Page::new(parts[i], size);
            page.data[..6].copy_from_slice(PART);
            page.data[6..14]
                .copy_from_slice(&parts.get(i + 1).copied().unwrap_or(END).to_le_bytes());
            page.data[14..DATA].copy_from_slice(&id.to_le_bytes());
            page.data[DATA..DATA + chunk.len()].copy_from_slice(chunk);
            file.write_page(&page)?;
        }
        let mut head = Page::new(id, size);
        HeapPage::set_slot_count(&mut head, 1);
        write_u32(&mut head.data, HEADER_SIZE, START as u32);
        write_u32(&mut head.data, HEADER_SIZE + 4, (size - START) as u32);
        head.data[START..START + 4].copy_from_slice(HEAD);
        write_u32(&mut head.data, START + 4, bytes.len() as u32);
        head.data[START + 8..START + 16].copy_from_slice(&parts[0].to_le_bytes());
        head.data[START + 16..PREFIX]
            .copy_from_slice(&crate::page_wal::checksum(bytes).to_le_bytes());
        head.data[PREFIX..].copy_from_slice(prefix);
        file.write_page(&head)?;
        Ok(id)
    }

    /// 先撤销首页引用，再回收已校验的续页
    pub(super) fn release(&mut self, file: &mut PageFile, pages: &[PageId]) -> io::Result<()> {
        for &id in pages {
            file.update_page(id, |page| {
                page.zero();
                page.data[..FREE.len()].copy_from_slice(FREE);
            })?;
            self.free.insert(id);
        }
        Ok(())
    }
}
