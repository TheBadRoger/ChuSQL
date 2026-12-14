use std::collections::{HashMap, HashSet};
use std::fs::{File, OpenOptions};
use std::io::{self, Read, Seek, SeekFrom, Write};
use std::path::Path;

use crate::page_wal::PageWal;

// 页管理：定长页的读写，外加一层页缓冲池。

pub type PageId = u64;

pub const DEFAULT_POOL_SIZE: usize = 64;

#[derive(Debug, Clone)]
pub struct Page {
    pub id: PageId,
    pub data: Vec<u8>,
}

impl Page {
    /// 新建一页，全 0
    pub fn new(id: PageId, size: usize) -> Self {
        Page {
            id,
            data: vec![0u8; size],
        }
    }

    /// 清零
    pub fn zero(&mut self) {
        self.data.fill(0);
    }
}

#[derive(Debug)]
pub struct PageFile {
    file: File,
    journal: PageWal,
    page_size: usize,
    capacity: usize,
    cache: HashMap<PageId, Page>,
    last_used: HashMap<PageId, u64>,
    clock: u64,
    dirty: HashSet<PageId>,
    hits: u64,
    misses: u64,
}

impl PageFile {
    /// 打开页文件（默认池容量）
    pub fn open<P: AsRef<Path>>(path: P, page_size: usize) -> io::Result<Self> {
        Self::with_options(path, page_size, DEFAULT_POOL_SIZE)
    }

    /// 打开页文件并指定池容量
    pub fn with_options<P: AsRef<Path>>(
        path: P,
        page_size: usize,
        capacity: usize,
    ) -> io::Result<Self> {
        let mut file = OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(path.as_ref())?;
        let journal = PageWal::open(path.as_ref(), page_size, &mut file)?;
        Ok(PageFile {
            file,
            journal,
            page_size,
            capacity,
            cache: HashMap::new(),
            last_used: HashMap::new(),
            clock: 0,
            dirty: HashSet::new(),
            hits: 0,
            misses: 0,
        })
    }

    /// 标记后续页修改所属的提交点
    pub fn set_lsn(&mut self, lsn: u64) {
        self.journal.set_lsn(lsn);
    }

    /// 读取已记录的页提交 LSN
    pub fn page_lsn(&self, id: PageId) -> Option<u64> {
        self.journal.page_lsn(id)
    }

    /// 恢复镜像后核对堆文件是否被整页截短
    pub(crate) fn check_heap_extent(&mut self) -> io::Result<()> {
        let count = self.num_pages()?;
        self.journal.check_extent(count)
    }

    /// 页大小
    pub fn page_size(&self) -> usize {
        self.page_size
    }

    /// 池容量（页数）
    pub fn capacity(&self) -> usize {
        self.capacity
    }

    /// 当前缓存了多少页
    pub fn cached_pages(&self) -> usize {
        self.cache.len()
    }

    /// 命中次数
    pub fn hits(&self) -> u64 {
        self.hits
    }

    /// 未命中次数
    pub fn misses(&self) -> u64 {
        self.misses
    }

    /// 命中率
    pub fn hit_rate(&self) -> f64 {
        let total = self.hits + self.misses;
        if total == 0 {
            0.0
        } else {
            self.hits as f64 / total as f64
        }
    }

    /// 标记为最近使用
    fn touch(&mut self, id: PageId) {
        self.clock += 1;
        self.last_used.insert(id, self.clock);
    }

    /// 淘汰一个最冷的页
    fn evict_one(&mut self) -> io::Result<bool> {
        let victim = self
            .cache
            .keys()
            .min_by_key(|id| self.last_used.get(id).copied().unwrap_or(0))
            .copied();
        let Some(victim) = victim else {
            return Ok(false);
        };
        if self.dirty.contains(&victim) {
            let pages: Vec<_> = self
                .dirty
                .iter()
                .filter_map(|id| self.cache.get(id).cloned())
                .collect();
            let images: Vec<_> = pages
                .iter()
                .map(|page| (page.id, page.data.as_slice()))
                .collect();
            self.journal.prepare(&images)?;
            for page in &pages {
                self.write_image(page)?;
            }
            self.dirty.clear();
        }
        self.cache.remove(&victim);
        self.last_used.remove(&victim);
        Ok(true)
    }

    /// 将已记录镜像的页写入数据文件
    fn write_image(&mut self, page: &Page) -> io::Result<()> {
        self.file
            .seek(SeekFrom::Start(page.id * self.page_size as u64))?;
        self.file.write_all(&page.data)
    }

    /// 直接从文件读
    fn read_raw(&mut self, id: PageId) -> io::Result<Page> {
        let mut data = vec![0u8; self.page_size];
        self.file
            .seek(SeekFrom::Start(id * self.page_size as u64))?;
        self.file.read_exact(&mut data)?;
        Ok(Page { id, data })
    }

    /// 读一页（走缓存）
    pub fn read_page(&mut self, id: PageId) -> io::Result<Page> {
        self.note_access(id)?;
        Ok(self.cache[&id].clone())
    }

    /// 只读地用一页（走缓存，不整页拷贝）
    pub fn with_page<R>(&mut self, id: PageId, f: impl FnOnce(&Page) -> R) -> io::Result<R> {
        self.note_access(id)?;
        Ok(f(&self.cache[&id]))
    }

    /// 就地改一页（走缓存，不整页拷贝）
    pub fn update_page<R>(&mut self, id: PageId, f: impl FnOnce(&mut Page) -> R) -> io::Result<R> {
        self.note_access(id)?;
        let r = f(self.cache.get_mut(&id).expect("cached above"));
        self.dirty.insert(id);
        Ok(r)
    }

    /// 记一次访问：命中 / 未命中都记数
    fn note_access(&mut self, id: PageId) -> io::Result<()> {
        if self.cache.contains_key(&id) {
            self.hits += 1;
        } else {
            self.misses += 1;
            let p = self.read_raw(id)?;
            if self.cache.len() >= self.capacity {
                self.evict_one()?;
            }
            self.cache.insert(id, p);
        }
        self.touch(id);
        Ok(())
    }

    /// 写一页（走缓存）
    pub fn write_page(&mut self, page: &Page) -> io::Result<()> {
        if page.data.len() != self.page_size {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                format!(
                    "page has {} bytes, this file uses {}",
                    page.data.len(),
                    self.page_size
                ),
            ));
        }
        if self.cache.len() >= self.capacity && !self.cache.contains_key(&page.id) {
            self.evict_one()?;
        }
        self.cache.insert(page.id, page.clone());
        self.dirty.insert(page.id);
        self.touch(page.id);
        Ok(())
    }

    /// 末尾追加一页
    pub fn append_page(&mut self) -> io::Result<Page> {
        let id = self.num_pages()?;
        let page = Page::new(id, self.page_size);
        self.write_page(&page)?;
        Ok(page)
    }

    /// 文件里有多少页
    pub fn num_pages(&mut self) -> io::Result<PageId> {
        let len = self.file.metadata()?.len();
        let size = self.page_size as u64;
        if len % size != 0 {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!(
                    "file length {} is not a multiple of page size {} (did page.size change?)",
                    len, size
                ),
            ));
        }
        let on_disk = len / size;
        let cached_max = self.cache.keys().copied().max().map(|m| m + 1).unwrap_or(0);
        Ok(on_disk.max(cached_max))
    }

    /// 把脏页写回磁盘
    pub fn flush(&mut self) -> io::Result<()> {
        let pages: Vec<Page> = self
            .dirty
            .iter()
            .filter_map(|id| self.cache.get(id).cloned())
            .collect();
        let images: Vec<_> = pages
            .iter()
            .map(|page| (page.id, page.data.as_slice()))
            .collect();
        self.journal.prepare(&images)?;
        for page in &pages {
            self.write_image(page)?;
        }
        self.file.sync_all()?;
        self.journal.checkpoint()?;
        self.dirty.clear();
        Ok(())
    }

    /// flush 之后 fsync
    pub fn sync(&mut self) -> io::Result<()> {
        self.flush()
    }

    /// 清空文件
    pub fn truncate(&mut self) -> io::Result<()> {
        self.journal.reset()?;
        self.cache.clear();
        self.last_used.clear();
        self.dirty.clear();
        self.file.set_len(0)?;
        self.file.seek(SeekFrom::Start(0))?;
        Ok(())
    }
}

impl Drop for PageFile {
    /// 析构时把脏页写回
    fn drop(&mut self) {
        let _ = self.flush();
    }
}
