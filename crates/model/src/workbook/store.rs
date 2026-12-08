use crate::workbook::FormulaId;
use xlcalc_core::address::{in_grid, Rect};
use xlcalc_core::Value;

#[derive(Clone, Debug)]
pub enum Entry {
    Const(Value),
    Formula(FormulaId),
}
pub const BLOCK_BITS: u32 = 8;
pub const BLOCK: u32 = 1 << BLOCK_BITS;
pub const MASK: u32 = BLOCK - 1;
pub struct Block {
    pub cells: Box<[Option<Entry>]>,
    pub count: u32,

    pub formulas: u32,
}
impl Default for Block {
    fn default() -> Self {
        Block::new()
    }
}
impl Block {
    pub fn new() -> Block {
        Block {
            cells: (0..BLOCK).map(|_| None).collect(),
            count: 0,
            formulas: 0,
        }
    }

    #[inline]
    pub fn formula_word(&self, w: usize) -> u64 {
        let mut bits = 0u64;
        for (k, e) in self.cells[w << 6..(w + 1) << 6].iter().enumerate() {
            bits |= u64::from(matches!(e, Some(Entry::Formula(_)))) << k;
        }
        bits
    }
}

#[derive(Default)]
pub struct Column {
    pub blocks: Vec<Option<Block>>,

    pub stamp: u64,

    pub log: Vec<(u64, u32)>,

    pub vstamp: u64,

    pub epoch: std::sync::atomic::AtomicU64,

    pub formulas: u32,

    pub formula_blocks: Vec<u64>,
}

#[inline]
fn count_formula(total: &mut u32, bits: &mut Vec<u64>, bi: usize, n: &mut u32, arriving: bool) {
    let (w, bit) = (bi >> 6, 1u64 << (bi & 63));
    if arriving {
        *n += 1;
        *total += 1;
        if *n == 1 {
            if w >= bits.len() {
                bits.resize(w + 1, 0);
            }
            bits[w] |= bit;
        }
    } else {
        *n -= 1;
        *total -= 1;
        if *n == 0 {
            bits[w] &= !bit;
        }
    }
}

impl Column {
    #[inline]
    fn any_formula_block(&self, lo: usize, hi: usize) -> bool {
        if self.formulas == 0 || lo >= hi {
            return false;
        }
        let hi = hi.min(self.formula_blocks.len() << 6);
        if lo >= hi {
            return false;
        }
        let (w0, w1) = (lo >> 6, (hi + 63) >> 6);
        (w0..w1).any(|w| {
            let mut m = self.formula_blocks[w];
            if w == w0 {
                m &= !0u64 << (lo & 63);
            }
            if w + 1 == w1 && hi & 63 != 0 {
                m &= (1u64 << (hi & 63)) - 1;
            }
            m != 0
        })
    }
}

pub const LOG_LIMIT: usize = 4096;
pub fn stamp_write(stamps: &StampSource, stamp: &mut u64, log: &mut Vec<(u64, u32)>, row: u32) {
    *stamp = stamps.next();
    if log.len() >= LOG_LIMIT {
        log.drain(..LOG_LIMIT / 2);
    }
    log.push((*stamp, row));
}

#[derive(Clone)]
pub struct StampSource(std::sync::Arc<std::sync::atomic::AtomicU64>);
impl StampSource {
    pub fn new() -> Self {
        Self(std::sync::Arc::new(std::sync::atomic::AtomicU64::new(1)))
    }
    #[inline]
    pub fn next(&self) -> u64 {
        self.0.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    }
}
impl Default for StampSource {
    fn default() -> Self {
        Self::new()
    }
}

pub struct CellStore {
    pub stamps: StampSource,

    pub cols: Vec<Column>,

    pub row_counts: Vec<u32>,
    pub col_counts: Vec<u32>,
    pub len: usize,

    pub sticky: Option<Rect>,

    pub watch: Option<(u32, Vec<u32>)>,

    pub lookup: super::store_cache::LookupCache,

    pub clean: super::store_cache::CleanMemo,
}
impl std::fmt::Debug for CellStore {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "CellStore({} cells)", self.len)
    }
}
pub fn bump_up(v: &mut Vec<u32>, k: u32) {
    let k = k as usize;
    if k >= v.len() {
        v.resize(k + 1, 0);
    }
    v[k] += 1;
}
pub fn bump_down(v: &mut Vec<u32>, k: u32) {
    let k = k as usize;
    if let Some(n) = v.get_mut(k) {
        *n -= 1;
        if *n == 0 && k + 1 == v.len() {
            while v.last() == Some(&0) {
                v.pop();
            }
        }
    }
}

impl CellStore {
    pub fn new(stamps: StampSource) -> Self {
        Self {
            stamps,
            cols: Vec::new(),
            row_counts: Vec::new(),
            col_counts: Vec::new(),
            len: 0,
            sticky: None,
            watch: None,
            lookup: Default::default(),
            clean: Default::default(),
        }
    }

    #[inline]
    pub fn block(&self, row: u32, col: u32) -> Option<&Block> {
        self.cols
            .get(col as usize)?
            .blocks
            .get((row >> BLOCK_BITS) as usize)?
            .as_ref()
    }

    #[inline]
    pub fn column_stamp(&self, col: u32) -> u64 {
        self.cols.get(col as usize).map_or(0, |c| c.stamp)
    }

    pub fn note_value(&mut self, row: u32, col: u32) {
        self.lookup.invalidate(row, col);
        if let Some(c) = self.cols.get_mut(col as usize) {
            c.vstamp = c.vstamp.wrapping_add(1);
        }
    }

    #[inline]
    pub fn note_unclean(&self, col: u32) {
        if let Some(c) = self.cols.get(col as usize) {
            c.epoch
                .store(self.stamps.next(), std::sync::atomic::Ordering::Relaxed);
        }
    }

    pub fn note_unclean_all(&self) {
        for c in &self.cols {
            c.epoch
                .store(self.stamps.next(), std::sync::atomic::Ordering::Relaxed);
        }
    }

    #[inline]
    pub fn column_state(&self, col: u32) -> (u64, u64, u64) {
        self.cols.get(col as usize).map_or((0, 0, 0), |c| {
            (
                c.stamp,
                c.vstamp,
                c.epoch.load(std::sync::atomic::Ordering::Relaxed),
            )
        })
    }

    pub fn first_row_written_since(&self, col: u32, old: u64) -> Option<u32> {
        let c = self.cols.get(col as usize)?;
        if old == c.stamp {
            return Some(u32::MAX);
        }
        let i = c.log.binary_search_by_key(&old, |e| e.0).ok()?;
        Some(c.log[i + 1..].iter().map(|e| e.1).min().unwrap_or(u32::MAX))
    }

    pub fn only_row_written_since(&self, col: u32, old: u64, row: u32) -> bool {
        let Some(c) = self.cols.get(col as usize) else {
            return false;
        };
        if old == c.stamp {
            return true;
        }
        match c.log.binary_search_by_key(&old, |e| e.0) {
            Ok(i) => c.log[i + 1..].iter().all(|e| e.1 == row),
            Err(_) => false,
        }
    }

    #[inline]
    pub fn get(&self, row: u32, col: u32) -> Option<&Entry> {
        if !in_grid(row, col) {
            return None;
        }
        self.block(row, col)?.cells[(row & MASK) as usize].as_ref()
    }

    pub fn watch_row(&mut self, row: u32) {
        self.watch = Some((row, Vec::new()));
    }

    pub fn unwatch(&mut self) {
        self.watch = None;
    }

    pub fn take_watch_log(&mut self, row: u32) -> Option<Vec<u32>> {
        match &mut self.watch {
            Some((r, log)) if *r == row => Some(std::mem::take(log)),
            _ => None,
        }
    }

    #[inline]
    pub fn note_write(&mut self, row: u32, col: u32) {
        if let Some((r, log)) = &mut self.watch {
            if *r == row {
                log.push(col);
            }
        }
    }

    pub fn set(&mut self, row: u32, col: u32, e: Entry) -> Option<Entry> {
        if !in_grid(row, col) {
            debug_assert!(false, "cell {row},{col} off the grid");
            return None;
        }
        self.note_write(row, col);
        self.lookup.invalidate(row, col);
        let (ci, bi) = (col as usize, (row >> BLOCK_BITS) as usize);
        if ci >= self.cols.len() {
            self.cols.resize_with(ci + 1, Column::default);
        }
        let col_ref = &mut self.cols[ci];
        stamp_write(&self.stamps, &mut col_ref.stamp, &mut col_ref.log, row);
        let (prev, block_count) = Self::put(col_ref, bi, row, e);
        let cell = Rect::new(row, col, row, col);
        self.sticky = Some(self.sticky.map_or(cell, |b| b.union_bounds(&cell)));
        if prev.is_none() {
            *block_count += 1;
            self.len += 1;
            bump_up(&mut self.row_counts, row);
            bump_up(&mut self.col_counts, col);
        }
        prev
    }

    #[inline]
    fn put(column: &mut Column, bi: usize, row: u32, e: Entry) -> (Option<Entry>, &mut u32) {
        if bi >= column.blocks.len() {
            column.blocks.resize_with(bi + 1, || None);
        }
        let new_formula = matches!(e, Entry::Formula(_));
        let block = column.blocks[bi].get_or_insert_with(Block::new);
        let prev = block.cells[(row & MASK) as usize].replace(e);
        let old_formula = matches!(prev, Some(Entry::Formula(_)));
        if old_formula != new_formula {
            count_formula(
                &mut column.formulas,
                &mut column.formula_blocks,
                bi,
                &mut block.formulas,
                new_formula,
            );
        }
        (prev, &mut block.count)
    }

    pub fn set_fresh(&mut self, row: u32, col: u32, e: Entry) {
        if !in_grid(row, col) {
            debug_assert!(false, "cell {row},{col} off the grid");
            return;
        }
        let (ci, bi) = (col as usize, (row >> BLOCK_BITS) as usize);
        if ci >= self.cols.len() {
            self.cols.resize_with(ci + 1, Column::default);
        }
        let (prev, block_count) = Self::put(&mut self.cols[ci], bi, row, e);
        if prev.is_none() {
            *block_count += 1;
            self.len += 1;
            bump_up(&mut self.row_counts, row);
            bump_up(&mut self.col_counts, col);
        }
    }

    pub fn finish_fresh(&mut self) {
        for c in &mut self.cols {
            if c.blocks.iter().any(|b| b.is_some()) {
                c.stamp = self.stamps.next();
                c.log.clear();
            }
        }
        let dense = self.row_counts.iter().position(|&n| n > 0).and_then(|r0| {
            let c0 = self.col_counts.iter().position(|&n| n > 0)?;
            Some(Rect::new(
                r0 as u32,
                c0 as u32,
                self.row_counts.len() as u32 - 1,
                self.col_counts.len() as u32 - 1,
            ))
        });
        if let Some(b) = dense {
            self.sticky = Some(self.sticky.map_or(b, |x| x.union_bounds(&b)));
        }
    }

    pub fn remove(&mut self, row: u32, col: u32) -> Option<Entry> {
        if !in_grid(row, col) {
            return None;
        }
        self.note_write(row, col);
        self.lookup.invalidate(row, col);
        let column = self.cols.get_mut(col as usize)?;
        let bi = (row >> BLOCK_BITS) as usize;
        let block = column.blocks.get_mut(bi)?.as_mut()?;
        let prev = block.cells[(row & MASK) as usize].take()?;
        stamp_write(&self.stamps, &mut column.stamp, &mut column.log, row);
        if matches!(prev, Entry::Formula(_)) {
            count_formula(
                &mut column.formulas,
                &mut column.formula_blocks,
                bi,
                &mut block.formulas,
                false,
            );
        }
        block.count -= 1;
        if block.count == 0 {
            column.blocks[bi] = None;
            while matches!(column.blocks.last(), Some(None)) {
                column.blocks.pop();
            }
            while self.cols.last().is_some_and(|c| c.blocks.is_empty()) {
                self.cols.pop();
            }
        }
        self.len -= 1;
        bump_down(&mut self.row_counts, row);
        bump_down(&mut self.col_counts, col);
        Some(prev)
    }

    pub fn len(&self) -> usize {
        self.len
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    #[inline]
    pub fn sticky_bounds(&self) -> Option<Rect> {
        self.sticky
    }

    pub fn reset_sticky(&mut self, to: Option<Rect>) {
        self.sticky = to;
    }

    pub fn extend_sticky(&mut self, r: Rect) {
        self.sticky = Some(self.sticky.map_or(r, |b| b.union_bounds(&r)));
    }

    #[inline]
    pub fn bounds(&self) -> Option<Rect> {
        self.row_counts.iter().position(|&n| n > 0).and_then(|r0| {
            let c0 = self.col_counts.iter().position(|&n| n > 0)?;
            let r1 = self.row_counts.len() - 1;
            let c1 = self.col_counts.len() - 1;
            Some(Rect::new(r0 as u32, c0 as u32, r1 as u32, c1 as u32))
        })
    }

    #[inline]
    pub fn for_each_in<'s>(&'s self, rect: Rect, mut f: impl FnMut(u32, u32, &'s Entry)) {
        self.for_each_in_until(rect, |r, c, e| {
            f(r, c, e);
            true
        });
    }

    pub fn column_block(&self, col: u32, bi: u32) -> Option<&[Option<Entry>]> {
        Some(
            &self
                .cols
                .get(col as usize)?
                .blocks
                .get(bi as usize)?
                .as_ref()?
                .cells[..],
        )
    }

    pub fn formula_count(&self) -> usize {
        self.cols
            .iter()
            .flat_map(|c| c.blocks.iter().flatten())
            .map(|b| b.formulas as usize)
            .sum()
    }

    pub fn formula_words(&self, mut f: impl FnMut(u32, u32, u64)) {
        for (ci, c) in self.cols.iter().enumerate() {
            for (bi, b) in c.blocks.iter().enumerate() {
                let Some(b) = b.as_ref().filter(|b| b.formulas > 0) else {
                    continue;
                };
                for w in 0..(BLOCK >> 6) as usize {
                    let bits = b.formula_word(w);
                    if bits != 0 {
                        f(
                            ci as u32,
                            ((bi as u32) << BLOCK_BITS) + ((w as u32) << 6),
                            bits,
                        );
                    }
                }
            }
        }
    }

    #[inline]
    pub fn column_has_formula(&self, col: u32, r0: u32, r1: u32) -> bool {
        self.cols.get(col as usize).is_some_and(|c| {
            let lo = (r0 >> BLOCK_BITS) as usize;
            let hi = (r1 >> BLOCK_BITS) as usize + 1;
            let any = c.any_formula_block(lo, hi);
            debug_assert_eq!(any, Self::walk_has_formula(c, lo, hi));
            any
        })
    }

    pub fn walk_has_formula(c: &Column, lo: usize, hi: usize) -> bool {
        let hi = hi.min(c.blocks.len());
        lo < hi
            && c.blocks[lo..hi]
                .iter()
                .any(|b| b.as_ref().is_some_and(|b| b.formulas > 0))
    }

    #[inline]
    pub fn for_each_in_col<'s>(
        &'s self,
        col: u32,
        r0: u32,
        r1: u32,
        mut f: impl FnMut(u32, &'s Entry) -> bool,
    ) {
        let Some(c) = self.cols.get(col as usize) else {
            return;
        };
        let b1 = ((r1 >> BLOCK_BITS) as usize + 1).min(c.blocks.len());
        let b0 = (r0 >> BLOCK_BITS) as usize;
        for (bi, block) in c.blocks.iter().enumerate().take(b1).skip(b0) {
            let Some(block) = block else { continue };
            let base = (bi as u32) << BLOCK_BITS;
            let lo = r0.max(base) - base;
            let hi = r1.min(base + MASK) - base;
            for (i, slot) in block.cells[lo as usize..=hi as usize].iter().enumerate() {
                if let Some(e) = slot {
                    if !f(base + lo + i as u32, e) {
                        return;
                    }
                }
            }
        }
    }

    #[inline]
    pub fn for_each_in_until<'s>(
        &'s self,
        rect: Rect,
        mut f: impl FnMut(u32, u32, &'s Entry) -> bool,
    ) {
        if rect.c0 as usize >= self.cols.len() {
            return;
        }
        let c1 = rect.c1.min(self.cols.len() as u32 - 1);
        let cols = &self.cols[rect.c0 as usize..=c1 as usize];
        let b0 = (rect.r0 >> BLOCK_BITS) as usize;
        if cols.len() == 1 {
            let c = rect.c0;
            let blocks = &cols[0].blocks;
            let b1 = ((rect.r1 >> BLOCK_BITS) as usize + 1).min(blocks.len());
            for (bi, block) in blocks.iter().enumerate().take(b1).skip(b0) {
                let Some(block) = block else { continue };
                let base = (bi as u32) << BLOCK_BITS;
                let lo = rect.r0.max(base) - base;
                let hi = rect.r1.min(base + MASK) - base;
                for (i, slot) in block.cells[lo as usize..=hi as usize].iter().enumerate() {
                    if let Some(e) = slot {
                        if !f(base + lo + i as u32, c, e) {
                            return;
                        }
                    }
                }
            }
            return;
        }
        let maxb = cols.iter().map(|c| c.blocks.len()).max().unwrap_or(0);
        let b1 = ((rect.r1 >> BLOCK_BITS) as usize + 1).min(maxb);
        let mut current: smallvec::SmallVec<[(u32, &Block); 16]> = smallvec::SmallVec::new();
        for bi in b0..b1.max(b0) {
            current.clear();
            for (k, col) in cols.iter().enumerate() {
                if let Some(Some(block)) = col.blocks.get(bi) {
                    current.push((rect.c0 + k as u32, block));
                }
            }
            if current.is_empty() {
                continue;
            }
            let base = (bi as u32) << BLOCK_BITS;
            let lo = rect.r0.max(base);
            let hi = rect.r1.min(base + MASK);
            for r in lo..=hi {
                let i = (r - base) as usize;
                for (c, block) in &current {
                    if let Some(e) = &block.cells[i] {
                        if !f(r, *c, e) {
                            return;
                        }
                    }
                }
            }
        }
    }

    pub fn iter_rect(&self, rect: Rect) -> impl Iterator<Item = (u32, u32, &Entry)> + '_ {
        let mut v = Vec::new();
        self.for_each_in(rect, |r, c, e| v.push((r, c, e)));
        v.into_iter()
    }

    #[inline]
    pub fn iter_row(&self, row: u32, c0: u32, c1: u32) -> impl Iterator<Item = (u32, &Entry)> + '_ {
        let hi = (c1 as usize + 1).min(self.cols.len());
        let lo = (c0 as usize).min(hi);
        let dense = (lo..hi).filter_map(move |c| {
            self.block(row, c as u32)
                .and_then(|b| b.cells[(row & MASK) as usize].as_ref())
                .map(|e| (c as u32, e))
        });
        dense
    }

    pub fn iter(&self) -> impl Iterator<Item = (u32, u32, &Entry)> + '_ {
        let rect = self.bounds().unwrap_or(Rect::cell(0, 0));
        self.iter_rect(rect)
    }

    pub fn any_in(&self, rect: Rect, except: Option<(u32, u32)>) -> bool {
        let mut any = false;
        self.for_each_in(rect, |r, c, _| {
            if Some((r, c)) != except {
                any = true;
            }
        });
        any
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_core::address::{MAX_COLS, MAX_ROWS};

    fn n(x: f64) -> Entry {
        Entry::Const(Value::Number(x))
    }

    #[test]
    fn stores_sharing_a_source_issue_disjoint_stamps() {
        let src = StampSource::new();
        let mut a = CellStore::new(src.clone());
        let mut b = CellStore::new(a.stamps.clone());
        let mut seen = std::collections::HashSet::new();
        for i in 0..50 {
            a.set(i, 0, n(1.0));
            assert!(seen.insert(a.column_stamp(0)));
            b.set(i, 0, n(2.0));
            assert!(seen.insert(b.column_stamp(0)));
        }
        assert_eq!(seen.len(), 100);
    }

    #[test]
    fn reset_store_stamps_exceed_earlier_ones() {
        let mut s = CellStore::new(StampSource::new());
        for i in 0..20 {
            s.set(i, 0, n(1.0));
            s.set(i, 1, n(1.0));
        }
        let before = s.column_stamp(0).max(s.column_stamp(1));
        let mut s = CellStore::new(s.stamps.clone());
        s.set(0, 0, n(1.0));
        assert!(s.column_stamp(0) > before);
    }

    #[test]
    fn restored_source_never_reissues_a_stamp() {
        let m = crate::workbook::Model::new();
        let saved = m.stamps().clone();
        let mut st = CellStore::new(m.stamps().clone());
        st.set(0, 0, n(1.0));
        let before = st.column_stamp(0);
        for i in 0..10 {
            st.set(i, 0, n(2.0));
        }
        let last = st.column_stamp(0);
        let mut restored = CellStore::new(saved);
        restored.set(0, 0, n(3.0));
        assert!(before < last && restored.column_stamp(0) > last);
    }

    #[test]
    fn fresh_layout_equals_set() {
        let mut x = 0x9E3779B97F4A7C15u64;
        let mut rnd = |m: u32| {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            (x % m as u64) as u32
        };
        let rect = |r: Option<Rect>| r.map(|r| (r.r0, r.c0, r.r1, r.c1));
        for _ in 0..200 {
            let (mut a, mut b) = (
                CellStore::new(StampSource::new()),
                CellStore::new(StampSource::new()),
            );
            for i in 0..rnd(300) {
                let (r, c) = (rnd(900), rnd(6));
                let e = if rnd(3) == 0 {
                    Entry::Formula(i)
                } else {
                    n(i as f64)
                };
                a.set(r, c, e.clone());
                b.set_fresh(r, c, e);
            }
            b.finish_fresh();
            assert_eq!(a.len(), b.len());
            assert_eq!(rect(a.bounds()), rect(b.bounds()));
            assert_eq!(rect(a.sticky_bounds()), rect(b.sticky_bounds()));
            let cells = |s: &CellStore| -> Vec<String> {
                s.iter().map(|(r, c, e)| format!("{r} {c} {e:?}")).collect()
            };
            assert_eq!(cells(&a), cells(&b));
            for c in 0..8 {
                assert_eq!(a.column_stamp(c) != 0, b.column_stamp(c) != 0);
                assert_eq!(
                    a.column_has_formula(c, 0, 1000),
                    b.column_has_formula(c, 0, 1000)
                );
            }
        }
    }

    #[test]
    fn formula_summary_matches_recount() {
        fn check(s: &CellStore, g: &mut u64) {
            for c in &s.cols {
                let mut total = 0;
                for (bi, b) in c.blocks.iter().enumerate() {
                    let n = b.as_ref().map_or(0, |b| {
                        b.cells
                            .iter()
                            .filter(|e| matches!(e, Some(Entry::Formula(_))))
                            .count() as u32
                    });
                    assert_eq!(b.as_ref().map_or(0, |b| b.formulas), n);
                    let bit = c
                        .formula_blocks
                        .get(bi >> 6)
                        .is_some_and(|w| w & (1 << (bi & 63)) != 0);
                    assert_eq!(bit, n > 0, "block {bi}");
                    total += n;
                }
                assert_eq!(c.formulas, total);
                for (w, &bits) in c.formula_blocks.iter().enumerate() {
                    assert!(bits == 0 || w << 6 < c.blocks.len());
                }
            }
            for _ in 0..40 {
                let col = next(g) % 6;
                let (a, b) = (next(g) % 70_000, next(g) % 70_000);
                let (r0, r1) = (a.min(b), a.max(b));

                let scan = (r0 & !MASK..=r1 | MASK)
                    .any(|r| matches!(s.get(r, col), Some(Entry::Formula(_))));
                assert_eq!(s.column_has_formula(col, r0, r1), scan, "{col} {r0}..={r1}");
            }
        }
        fn next(g: &mut u64) -> u32 {
            *g = g
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (*g >> 33) as u32
        }
        let mut g = 7u64;
        for round in 0..6 {
            let mut s = CellStore::new(StampSource::new());
            for step in 0..3000 {
                let col = next(&mut g) % 6;

                let row = if next(&mut g).is_multiple_of(2) {
                    next(&mut g) % 1024
                } else {
                    next(&mut g) % 70_000
                };
                let e = if next(&mut g).is_multiple_of(2) {
                    Entry::Formula(next(&mut g))
                } else {
                    n(1.0)
                };
                if next(&mut g) % 5 < 3 {
                    s.set(row, col, e);
                } else {
                    s.remove(row, col);
                }
                if step % 50 == 0 {
                    check(&s, &mut g);
                }
            }
            check(&s, &mut g);

            let mut f = CellStore::new(s.stamps.clone());
            let shift = 1000 * round;
            for (r, c, e) in s.iter() {
                f.set_fresh(r.saturating_add(shift), c, e.clone());
            }
            f.finish_fresh();
            check(&f, &mut g);

            let all: Vec<(u32, u32)> = s.iter().map(|(r, c, _)| (r, c)).collect();
            for (r, c) in all {
                s.remove(r, c);
            }
            check(&s, &mut g);
            assert!(s.cols.iter().all(|c| c.formulas == 0));
        }
    }

    #[test]
    fn set_get_remove_bounds() {
        let mut s = CellStore::new(StampSource::new());
        assert!(s.bounds().is_none());
        assert!(s.set(5, 3, n(1.0)).is_none());
        assert!(s.set(1000, 7, n(2.0)).is_none());
        assert!(s.set(5, 3, n(3.0)).is_some());
        assert_eq!(s.len(), 2);
        assert!(matches!(s.get(5, 3), Some(Entry::Const(_))));
        assert!(s.get(5, 4).is_none());
        assert!(s.get(5000, 100).is_none());
        let b = s.bounds().unwrap();
        assert_eq!((b.r0, b.c0, b.r1, b.c1), (5, 3, 1000, 7));
        assert!(s.remove(1000, 7).is_some());
        assert!(s.remove(1000, 7).is_none());
        let b = s.bounds().unwrap();
        assert_eq!((b.r0, b.c0, b.r1, b.c1), (5, 3, 5, 3));
        s.remove(5, 3);
        assert!(s.bounds().is_none());
        assert_eq!(s.len(), 0);
    }

    #[test]
    fn row_major_iteration_and_clamping() {
        let mut s = CellStore::new(StampSource::new());
        for r in [0u32, 300, 700] {
            for c in [1u32, 2] {
                s.set(r, c, n(1.0));
            }
        }
        let mut seen = Vec::new();
        s.for_each_in(Rect::new(0, 0, 2_000_000, 20_000), |r, c, _| {
            seen.push((r, c))
        });
        assert_eq!(
            seen,
            vec![(0, 1), (0, 2), (300, 1), (300, 2), (700, 1), (700, 2)]
        );
        let mut seen = Vec::new();
        s.for_each_in(Rect::new(300, 2, 700, 2), |r, c, _| seen.push((r, c)));
        assert_eq!(seen, vec![(300, 2), (700, 2)]);
        assert_eq!(s.iter_row(300, 0, 10).count(), 2);
        assert_eq!(s.iter_row(300, 5, 10).count(), 0);
        let mut k = 0;
        s.for_each_in_until(Rect::new(0, 0, 800, 3), |_, _, _| {
            k += 1;
            k < 3
        });
        assert_eq!(k, 3);
        assert!(!s.column_has_formula(1, 0, 800));
        s.set(300, 1, Entry::Formula(FormulaId::default()));
        assert!(s.column_has_formula(1, 0, 800));
        assert!(!s.column_has_formula(1, 600, 800));
    }

    #[test]
    fn grid_edge_and_out_of_grid_addresses() {
        let (rows, cols) = (MAX_ROWS, MAX_COLS);
        let mut s = CellStore::new(StampSource::new());
        assert!(s.set(rows - 1, cols - 1, n(1.0)).is_none());
        assert!(
            matches!(s.get(rows - 1, cols - 1), Some(Entry::Const(Value::Number(x))) if *x == 1.0)
        );
        assert_eq!(s.len(), 1);

        for &(r, c) in &[(rows, 0), (0, cols), (u32::MAX, u32::MAX), (7, u32::MAX)] {
            assert!(s.get(r, c).is_none());
            assert!(s.remove(r, c).is_none());
        }
        let b = s.bounds().unwrap();
        assert_eq!(
            (b.r0, b.c0, b.r1, b.c1),
            (rows - 1, cols - 1, rows - 1, cols - 1)
        );

        let mut seen = Vec::new();
        s.for_each_in(Rect::new(0, 0, u32::MAX, u32::MAX), |r, c, _| {
            seen.push((r, c))
        });
        assert_eq!(seen, vec![(rows - 1, cols - 1)]);
        assert_eq!(s.iter_row(rows - 1, 0, u32::MAX).count(), 1);
        assert!(!s.column_has_formula(cols, 0, u32::MAX));
        assert!(s.remove(rows - 1, cols - 1).is_some());
        assert_eq!(s.len(), 0);
        assert!(s.bounds().is_none());
        assert_eq!(s.iter().count(), 0);
    }

    #[test]
    #[cfg(debug_assertions)]
    #[should_panic(expected = "off the grid")]
    fn off_grid_write_is_a_caller_bug() {
        CellStore::new(StampSource::new()).set(MAX_ROWS, 0, n(1.0));
    }
}
