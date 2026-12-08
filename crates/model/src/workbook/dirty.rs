use xlcalc_core::address::Rect;

pub const PAGE_ROWS: u32 = 4096;
pub struct Page {
    pub mask: u64,
    pub words: [u64; 64],
}
impl Page {
    pub fn from_words(words: [u64; 64]) -> Box<Page> {
        let mask = words
            .iter()
            .enumerate()
            .fold(0u64, |m, (w, &x)| m | (u64::from(x != 0) << w));
        Box::new(Page { mask, words })
    }
}

#[derive(Default)]
pub struct Col {
    pub occ: Vec<u64>,
    pub pages: Vec<Option<Box<Page>>>,
}

pub fn bits_in(occ: &[u64], lo: usize, hi: usize, mut f: impl FnMut(usize) -> bool) -> bool {
    if lo > hi || occ.is_empty() {
        return true;
    }
    let last = (hi >> 6).min(occ.len() - 1);
    for (w, &word) in occ.iter().enumerate().take(last + 1).skip(lo >> 6) {
        let mut bits = word;
        if w == lo >> 6 {
            bits &= !0u64 << (lo & 63);
        }
        if w == hi >> 6 {
            bits &= !0u64 >> (63 - (hi & 63));
        }
        while bits != 0 {
            let b = bits.trailing_zeros() as usize;
            bits &= bits - 1;
            if !f((w << 6) | b) {
                return false;
            }
        }
    }
    true
}
pub fn set_bit(occ: &mut Vec<u64>, i: usize) {
    if occ.len() <= i >> 6 {
        occ.resize((i >> 6) + 1, 0);
    }
    occ[i >> 6] |= 1u64 << (i & 63);
}
impl Col {
    pub fn insert(&mut self, row: u32) -> bool {
        let p = (row / PAGE_ROWS) as usize;
        if self.pages.len() <= p {
            self.pages.resize_with(p + 1, || None);
        }
        let page = self.pages[p].get_or_insert_with(|| {
            Box::new(Page {
                mask: 0,
                words: [0; 64],
            })
        });
        let w = ((row % PAGE_ROWS) >> 6) as usize;
        let bit = 1u64 << (row & 63);
        let fresh = page.words[w] & bit == 0;
        page.words[w] |= bit;
        page.mask |= 1u64 << w;
        set_bit(&mut self.occ, p);
        fresh
    }

    pub fn insert_bits(&mut self, base: u32, bits: u64) -> u32 {
        debug_assert_eq!(base % 64, 0);
        let p = (base / PAGE_ROWS) as usize;
        if self.pages.len() <= p {
            self.pages.resize_with(p + 1, || None);
        }
        let page = self.pages[p].get_or_insert_with(|| {
            Box::new(Page {
                mask: 0,
                words: [0; 64],
            })
        });
        let w = ((base % PAGE_ROWS) >> 6) as usize;
        let fresh = (bits & !page.words[w]).count_ones();
        page.words[w] |= bits;
        page.mask |= 1u64 << w;
        set_bit(&mut self.occ, p);
        fresh
    }

    pub fn remove(&mut self, row: u32) -> (bool, bool) {
        let p = (row / PAGE_ROWS) as usize;
        let Some(Some(page)) = self.pages.get_mut(p) else {
            return (false, false);
        };
        let w = ((row % PAGE_ROWS) >> 6) as usize;
        let bit = 1u64 << (row & 63);
        let was = page.words[w] & bit != 0;
        page.words[w] &= !bit;
        if page.words[w] == 0 {
            page.mask &= !(1u64 << w);
            if page.mask == 0 {
                self.pages[p] = None;
                self.occ[p >> 6] &= !(1u64 << (p & 63));
                return (was, self.occ.iter().all(|&o| o == 0));
            }
        }
        (was, false)
    }

    pub fn remove_bits(&mut self, base: u32, bits: u64) -> (u32, bool) {
        debug_assert_eq!(base % 64, 0);
        let p = (base / PAGE_ROWS) as usize;
        let Some(Some(page)) = self.pages.get_mut(p) else {
            return (0, false);
        };
        let w = ((base % PAGE_ROWS) >> 6) as usize;
        let was = (page.words[w] & bits).count_ones();
        page.words[w] &= !bits;
        if page.words[w] == 0 {
            page.mask &= !(1u64 << w);
            if page.mask == 0 {
                self.pages[p] = None;
                self.occ[p >> 6] &= !(1u64 << (p & 63));
                return (was, self.occ.iter().all(|&o| o == 0));
            }
        }
        (was, false)
    }

    pub fn range_while(&self, r0: u32, r1: u32, mut f: impl FnMut(u32) -> bool) -> bool {
        if r0 > r1 {
            return true;
        }
        bits_in(
            &self.occ,
            (r0 / PAGE_ROWS) as usize,
            (r1 / PAGE_ROWS) as usize,
            |p| {
                let Some(Some(page)) = self.pages.get(p) else {
                    return true;
                };
                let base = p as u32 * PAGE_ROWS;
                let lo = r0.max(base) - base;
                let hi = r1.min(base + (PAGE_ROWS - 1)) - base;
                bits_in(
                    std::slice::from_ref(&page.mask),
                    (lo >> 6) as usize,
                    (hi >> 6) as usize,
                    |w| {
                        let mut bits = page.words[w];
                        if w as u32 == lo >> 6 {
                            bits &= !0u64 << (lo & 63);
                        }
                        if w as u32 == hi >> 6 {
                            bits &= !0u64 >> (63 - (hi & 63));
                        }
                        while bits != 0 {
                            let b = bits.trailing_zeros();
                            bits &= bits - 1;
                            if !f(base + ((w as u32) << 6) + b) {
                                return false;
                            }
                        }
                        true
                    },
                )
            },
        )
    }
}

#[derive(Default)]
pub struct DirtyIndex {
    pub occ: Vec<u64>,
    pub cols: Vec<Option<Box<Col>>>,

    pub count: usize,
}
impl DirtyIndex {
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.count == 0
    }

    pub fn insert(&mut self, row: u32, col: u32) {
        let c = col as usize;
        if self.cols.len() <= c {
            self.cols.resize_with(c + 1, || None);
        }
        let column = self.cols[c].get_or_insert_with(Box::default);
        if column.insert(row) {
            self.count += 1;
        }
        set_bit(&mut self.occ, c);
    }

    pub fn put_page(&mut self, col: u32, p: usize, page: Box<Page>) {
        let c = col as usize;
        if self.cols.len() <= c {
            self.cols.resize_with(c + 1, || None);
        }
        let column = self.cols[c].get_or_insert_with(Box::default);
        if column.pages.len() <= p {
            column.pages.resize_with(p + 1, || None);
        }
        debug_assert!(
            column.pages[p].is_none(),
            "page {p} of column {col} is empty"
        );
        self.count += page
            .words
            .iter()
            .map(|w| w.count_ones() as usize)
            .sum::<usize>();
        column.pages[p] = Some(page);
        set_bit(&mut column.occ, p);
        set_bit(&mut self.occ, c);
    }

    pub fn insert_bits(&mut self, base: u32, col: u32, bits: u64) {
        let c = col as usize;
        if self.cols.len() <= c {
            self.cols.resize_with(c + 1, || None);
        }
        let column = self.cols[c].get_or_insert_with(Box::default);
        self.count += column.insert_bits(base, bits) as usize;
        set_bit(&mut self.occ, c);
    }

    pub fn remove(&mut self, row: u32, col: u32) {
        let c = col as usize;
        let Some(Some(column)) = self.cols.get_mut(c) else {
            return;
        };
        let (was, empty) = column.remove(row);
        if was {
            self.count -= 1;
        }
        if empty {
            self.cols[c] = None;
            self.occ[c >> 6] &= !(1u64 << (c & 63));
        }
    }

    pub fn remove_bits(&mut self, base: u32, col: u32, bits: u64) {
        let c = col as usize;
        let Some(Some(column)) = self.cols.get_mut(c) else {
            return;
        };
        let (was, empty) = column.remove_bits(base, bits);
        self.count -= was as usize;
        if empty {
            self.cols[c] = None;
            self.occ[c >> 6] &= !(1u64 << (c & 63));
        }
    }

    pub fn in_rect(&self, rect: &Rect, mut f: impl FnMut(u32, u32)) {
        self.in_rect_while(rect, |r, c| {
            f(r, c);
            true
        });
    }

    pub fn in_rect_while(&self, rect: &Rect, mut f: impl FnMut(u32, u32) -> bool) {
        if self.count == 0 {
            return;
        }
        bits_in(&self.occ, rect.c0 as usize, rect.c1 as usize, |c| {
            let Some(Some(col)) = self.cols.get(c) else {
                return true;
            };
            col.range_while(rect.r0, rect.r1, |r| f(r, c as u32))
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeSet;

    struct Lcg(u64);
    impl Lcg {
        fn next(&mut self, n: u32) -> u32 {
            self.0 = self
                .0
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            ((self.0 >> 33) % n as u64) as u32
        }
    }

    #[test]
    fn remove_bits_matches_repeated_remove() {
        for (seed, cols, rows) in [(7u64, 3u32, 9000u32), (8, 20, 300), (9, 2, 70_000)] {
            let mut g = Lcg(seed);
            let (mut a, mut b) = (DirtyIndex::default(), DirtyIndex::default());
            for _ in 0..200 {
                for _ in 0..g.next(40) {
                    let (c, r) = (g.next(cols), g.next(rows));
                    a.insert(r, c);
                    b.insert(r, c);
                }
                for _ in 0..g.next(60) {
                    let (c, r) = (g.next(cols), g.next(rows));
                    let base = r & !63;
                    let bits = match g.next(3) {
                        0 => !0u64,
                        1 => 1 << (r & 63),
                        _ => u64::from(g.next(u32::MAX)) << 32 | u64::from(g.next(u32::MAX)),
                    };
                    a.remove_bits(base, c, bits);
                    for k in 0..64 {
                        if bits & (1 << k) != 0 {
                            b.remove(base + k, c);
                        }
                    }
                    assert_eq!(a.count, b.count);
                    assert_eq!(a.occ, b.occ);
                    for (ca, cb) in a.cols.iter().zip(&b.cols) {
                        assert_eq!(ca.is_some(), cb.is_some());
                        if let (Some(ca), Some(cb)) = (ca, cb) {
                            assert_eq!(ca.occ, cb.occ);
                            assert_eq!(
                                ca.pages.iter().map(Option::is_some).collect::<Vec<_>>(),
                                cb.pages.iter().map(Option::is_some).collect::<Vec<_>>()
                            );
                        }
                    }
                }
                let all = Rect::new(0, 0, u32::MAX - 1, u32::MAX - 1);
                let (mut pa, mut pb) = (Vec::new(), Vec::new());
                a.in_rect(&all, |r, c| pa.push((r, c)));
                b.in_rect(&all, |r, c| pb.push((r, c)));
                assert_eq!(pa, pb);
                assert_eq!(pa.len(), a.count);
            }

            for c in 0..cols {
                for base in (0..rows).step_by(64) {
                    a.remove_bits(base, c, !0);
                }
            }
            assert!(a.is_empty());
            assert!(a.cols.iter().all(Option::is_none));
            assert!(a.occ.iter().all(|&o| o == 0));
        }
    }

    #[test]
    fn matches_a_btreeset_model() {
        for (seed, cols, rows) in [(1u64, 4u32, 300u32), (2, 40, 20_000), (3, 3, 1_048_576)] {
            let mut g = Lcg(seed);
            let mut idx = DirtyIndex::default();
            let mut model: BTreeSet<(u32, u32)> = BTreeSet::new();
            for step in 0..20_000 {
                let (c, r) = (g.next(cols), g.next(rows));
                match g.next(4) {
                    0 | 1 => {
                        idx.insert(r, c);
                        model.insert((c, r));
                    }
                    3 => {
                        let base = r & !63;
                        let mut bits = (u64::from(g.next(u32::MAX)) << 32
                            | u64::from(g.next(u32::MAX)))
                            >> g.next(64)
                            | 1 << (r & 63);
                        if rows - base < 64 {
                            bits &= (1 << (rows - base)) - 1;
                        }
                        idx.insert_bits(base, c, bits);
                        for b in 0..64 {
                            if bits & (1 << b) != 0 {
                                model.insert((c, base + b));
                            }
                        }
                    }
                    _ => {
                        idx.remove(r, c);
                        model.remove(&(c, r));
                    }
                }
                assert_eq!(idx.is_empty(), model.is_empty());
                if step % 25 == 0 {
                    let (c0, c1) = (g.next(cols), g.next(cols));
                    let (r0, r1) = (g.next(rows), g.next(rows));
                    let rect = Rect::new(r0.min(r1), c0.min(c1), r0.max(r1), c0.max(c1));
                    let want: Vec<(u32, u32)> = model
                        .iter()
                        .filter(|&&(c, r)| rect.contains(r, c))
                        .map(|&(c, r)| (r, c))
                        .collect();
                    let mut got = Vec::new();
                    idx.in_rect(&rect, |r, c| got.push((r, c)));
                    assert_eq!(got, want);
                    let stop = g.next(4) as usize;
                    let mut part = Vec::new();
                    idx.in_rect_while(&rect, |r, c| {
                        part.push((r, c));
                        part.len() <= stop
                    });
                    assert_eq!(part, want[..want.len().min(stop + 1)]);
                }
            }
            let all = Rect::new(0, 0, u32::MAX - 1, u32::MAX - 1);
            let mut n = 0;
            idx.in_rect(&all, |_, _| n += 1);
            assert_eq!(n, model.len());
            let gone: Vec<(u32, u32)> = model.iter().copied().collect();
            for &(col, row) in &gone {
                idx.remove(row, col);
            }
            assert!(idx.is_empty());
        }
    }
}
