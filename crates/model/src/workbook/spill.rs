use crate::workbook::FormulaId;
use rstar::primitives::{GeomWithData, Rectangle};
use rstar::{RTree, AABB};
use rustc_hash::FxHashMap;
use xlcalc_core::address::Rect;
use xlcalc_core::Value;
pub type SpillEntry = GeomWithData<Rectangle<[i64; 2]>, FormulaId>;
pub fn entry(fid: FormulaId, r: &Rect) -> SpillEntry {
    GeomWithData::new(
        Rectangle::from_corners([r.r0 as i64, r.c0 as i64], [r.r1 as i64, r.c1 as i64]),
        fid,
    )
}

#[derive(Default, Debug)]
pub struct SpillIndex {
    pub tree: RTree<SpillEntry>,

    pub active: FxHashMap<FormulaId, Rect>,

    pub blocked: FxHashMap<FormulaId, Rect>,

    pub holed: FxHashMap<FormulaId, Holed>,

    pub cut_kept: FxHashMap<FormulaId, u32>,

    pub stale: FxHashMap<FormulaId, u32>,

    pub rw: u32,

    pub carry: FxHashMap<FormulaId, Carry>,

    pub outside: FxHashMap<FormulaId, FxHashMap<(u32, u32), Value>>,

    overlap: bool,
}

#[derive(Debug, Clone)]
pub struct Carry {
    pub live: Vec<(u32, u32)>,
    pub outside: FxHashMap<(u32, u32), Value>,
    pub rw: u32,
}

#[derive(Debug, Clone)]
pub struct Holed {
    pub live: Vec<(u32, u32)>,
    pub fresh: Vec<(u32, u32)>,

    pub rw: u32,

    pub revived: bool,

    pub snap: FxHashMap<(u32, u32), Value>,

    pub frozen: FxHashMap<(u32, u32), Value>,
}

pub fn block_end(row: u32) -> u32 {
    row | 15
}
impl Holed {
    pub fn revive(&mut self, rect: Rect, write: bool) {
        self.revived = true;
        let end = block_end(self.rw).min(rect.r1);
        for r in rect.r0..=end {
            for c in rect.c0..=rect.c1 {
                if !self.live.contains(&(r, c)) && !self.fresh.contains(&(r, c)) {
                    self.live.push((r, c));
                    if let (false, Some(v)) = (write, self.snap.get(&(r, c))) {
                        self.frozen.insert((r, c), v.clone());
                    }
                }
            }
        }
        self.live.sort_unstable();
    }

    pub fn covers(&self, rect: Rect) -> bool {
        (rect.r0..=rect.r1).all(|r| {
            (rect.c0..=rect.c1).all(|c| self.live.contains(&(r, c)) || self.fresh.contains(&(r, c)))
        })
    }
}

#[derive(Debug, Clone)]
pub enum SpillSource {
    At(u32, u32),

    Zero,

    Value(Value),
}
impl SpillIndex {
    pub fn set_active(&mut self, fid: FormulaId, rect: Rect) {
        self.set_active_with(fid, rect, false);
    }

    pub fn set_active_alone(&mut self, fid: FormulaId, rect: Rect) {
        self.set_active_with(fid, rect, true);
    }

    fn set_active_with(&mut self, fid: FormulaId, rect: Rect, alone: bool) {
        self.blocked.remove(&fid);
        if let Some(c) = self.carry.remove(&fid) {
            self.holed.remove(&fid);

            if let Some(r) = self.stale.get_mut(&fid) {
                *r = c.rw;
            }
            let live: Vec<(u32, u32)> = c
                .live
                .into_iter()
                .filter(|&(r, col)| rect.contains(r, col))
                .collect();
            let full = (rect.r0..=rect.r1)
                .all(|r| (rect.c0..=rect.c1).all(|col| live.contains(&(r, col))));
            if !full {
                self.holed.insert(
                    fid,
                    Holed {
                        live,
                        fresh: Vec::new(),
                        rw: c.rw,
                        revived: false,
                        snap: FxHashMap::default(),
                        frozen: FxHashMap::default(),
                    },
                );
                let out: FxHashMap<(u32, u32), Value> = c
                    .outside
                    .into_iter()
                    .filter(|&((r, col), _)| !rect.contains(r, col))
                    .collect();
                if !out.is_empty() {
                    self.outside.insert(fid, out);
                }
            }
        } else if let Some(rw) = self.cut_kept.remove(&fid) {
            self.layout(fid, rect, rw);
        } else if let (Some(h), Some(&prev)) = (self.holed.get_mut(&fid), self.active.get(&fid)) {
            if prev == rect {
                return;
            }
            h.frozen.clear();
            self.outside.remove(&fid);

            let fresh = std::mem::take(&mut h.fresh);
            h.live.extend(fresh);
            h.live.sort_unstable();
            if h.covers(prev) {
                self.holed.remove(&fid);
            } else {
                let grew =
                    (rect.r0..=rect.r1).any(|r| (rect.c0..=rect.c1).any(|c| !prev.contains(r, c)));

                let kept = Rect::new(
                    rect.r0.max(prev.r0),
                    rect.c0.max(prev.c0),
                    rect.r1.min(prev.r1),
                    rect.c1.min(prev.c1),
                );
                if (grew || h.revived) && kept.r0 <= kept.r1 && kept.c0 <= kept.c1 {
                    h.revive(kept, true);
                }
                h.live.retain(|&(r, c)| rect.contains(r, c));
                for r in rect.r0..=rect.r1 {
                    for c in rect.c0..=rect.c1 {
                        if !prev.contains(r, c) {
                            h.fresh.push((r, c));
                        }
                    }
                }
                if h.covers(rect) && h.fresh.is_empty() {
                    self.holed.remove(&fid);
                }
            }
        }
        self.put_active(fid, rect, alone);
        let last = match self.holed.get(&fid) {
            Some(h) => h.live.iter().chain(&h.fresh).map(|x| x.0).max(),
            None => Some(rect.r1),
        };
        if let Some(last) = last {
            self.note_rows(Some(last));
        }
    }

    pub fn layout(&mut self, fid: FormulaId, rect: Rect, rw: u32) {
        let rw = rw.max(rect.r0);
        if rect.r1 <= rw {
            self.holed.remove(&fid);
            return;
        }
        let mut live = Vec::new();
        for r in rect.r0..=rw {
            for c in rect.c0..=rect.c1 {
                live.push((r, c));
            }
        }
        self.holed.insert(
            fid,
            Holed {
                live,
                fresh: Vec::new(),
                rw,
                revived: false,
                snap: FxHashMap::default(),
                frozen: FxHashMap::default(),
            },
        );
    }

    pub fn set_blocked(&mut self, fid: FormulaId, rect: Rect) {
        self.drop_active(fid);
        self.holed.remove(&fid);
        self.blocked.insert(fid, rect);
    }

    fn is_clear(&self) -> bool {
        self.active.is_empty()
            && self.blocked.is_empty()
            && self.holed.is_empty()
            && self.cut_kept.is_empty()
            && self.stale.is_empty()
            && self.carry.is_empty()
            && self.outside.is_empty()
    }

    pub fn holds(&self, fid: FormulaId) -> bool {
        !self.is_clear()
            && (self.active.contains_key(&fid)
                || self.blocked.contains_key(&fid)
                || self.holed.contains_key(&fid)
                || self.cut_kept.contains_key(&fid)
                || self.stale.contains_key(&fid)
                || self.carry.contains_key(&fid)
                || self.outside.contains_key(&fid))
    }

    pub fn remove(&mut self, fid: FormulaId) -> Option<Rect> {
        if self.is_clear() {
            return None;
        }
        self.blocked.remove(&fid);
        self.holed.remove(&fid);
        self.cut_kept.remove(&fid);
        self.stale.remove(&fid);
        self.carry.remove(&fid);
        self.outside.remove(&fid);
        self.drop_active(fid)
    }

    fn put_active(&mut self, fid: FormulaId, rect: Rect, alone: bool) {
        if let Some(old) = self.active.insert(fid, rect) {
            if old == rect {
                return;
            }
            self.tree.remove(&entry(fid, &old));
        }
        debug_assert!(
            !alone || !self.any_intersecting_except(&rect, fid),
            "a spill stored as alone intersects another active spill"
        );
        if !alone && !self.overlap {
            self.overlap = self.any_intersecting_except(&rect, fid);
        }
        self.tree.insert(entry(fid, &rect));
    }

    pub fn drop_active(&mut self, fid: FormulaId) -> Option<Rect> {
        let old = self.active.remove(&fid)?;
        self.tree.remove(&entry(fid, &old));
        if self.active.is_empty() {
            self.overlap = false;
        }
        Some(old)
    }

    #[inline]
    pub fn alone(&self, fid: FormulaId, rect: &Rect) -> bool {
        let yes = !self.overlap && self.active.get(&fid) == Some(rect);
        debug_assert!(
            !yes || !self.any_intersecting_except(rect, fid),
            "active spills overlap while none is noted"
        );
        yes
    }

    #[inline]
    pub fn any_intersecting_except(&self, rect: &Rect, except: FormulaId) -> bool {
        if self.active.is_empty() {
            return false;
        }
        let env = AABB::from_corners(
            [rect.r0 as i64, rect.c0 as i64],
            [rect.r1 as i64, rect.c1 as i64],
        );
        self.tree
            .locate_in_envelope_intersecting(&env)
            .any(|e| e.data != except)
    }

    pub fn reset(&mut self) {
        *self = Self {
            cut_kept: std::mem::take(&mut self.cut_kept),
            stale: std::mem::take(&mut self.stale),
            carry: std::mem::take(&mut self.carry),
            outside: std::mem::take(&mut self.outside),
            rw: self.rw,
            ..Self::default()
        };
    }

    pub fn note_cut_anchor(&mut self, fid: FormulaId, last_row: u32, circular: bool) {
        let rw = self.rw.max(last_row);
        if circular {
            self.cut_kept.insert(fid, rw);
        }
        self.stale.insert(fid, rw);
    }

    pub fn carry_cut(&mut self, fid: FormulaId, from: (u32, u32), to: (u32, u32)) {
        let Some(h) = self.holed.get(&fid) else {
            return;
        };
        let mut live: Vec<(u32, u32)> = h.live.iter().copied().filter(|&p| p != from).collect();
        live.push(to);
        live.sort_unstable();
        let outside = h
            .snap
            .iter()
            .map(|(&p, v)| (p, v.clone()))
            .collect::<FxHashMap<_, _>>();
        self.carry.insert(
            fid,
            Carry {
                live,
                outside,
                rw: h.rw,
            },
        );
    }

    pub fn touch(&mut self) {
        self.stale.clear();
    }

    pub fn relayout(&mut self) {
        let stale: Vec<(FormulaId, u32)> = self.stale.iter().map(|(&f, &r)| (f, r)).collect();
        for (fid, floor) in stale {
            if let Some(&rect) = self.active.get(&fid) {
                self.layout(fid, rect, floor);
            }
        }
    }

    pub fn note_rows(&mut self, last: Option<u32>) {
        let Some(last) = last else {
            return;
        };
        if last <= self.rw {
            return;
        }
        self.rw = last;
        for (fid, h) in self.holed.iter_mut() {
            if !h.revived && last > h.rw {
                if let Some(&rect) = self.active.get(fid) {
                    h.revive(rect, false);
                }
            }
        }
    }

    pub fn snapshot_cells(&self, fid: FormulaId) -> Vec<(u32, u32)> {
        let (Some(h), Some(rect)) = (self.holed.get(&fid), self.active.get(&fid)) else {
            return Vec::new();
        };
        if h.revived || !h.snap.is_empty() {
            return Vec::new();
        }
        let end = block_end(h.rw).min(rect.r1);
        let mut out = Vec::new();
        for r in rect.r0..=end {
            for c in rect.c0..=rect.c1 {
                if !h.live.contains(&(r, c)) {
                    out.push((r, c));
                }
            }
        }
        out
    }

    pub fn set_snapshot(&mut self, fid: FormulaId, values: Vec<((u32, u32), Value)>) {
        if let Some(h) = self.holed.get_mut(&fid) {
            h.snap = values.into_iter().collect();
        }
    }

    pub fn is_hole(&self, fid: FormulaId, row: u32, col: u32) -> bool {
        self.holed
            .get(&fid)
            .is_some_and(|h| !h.live.contains(&(row, col)) && !h.fresh.contains(&(row, col)))
    }

    pub fn source(&self, fid: FormulaId, row: u32, col: u32) -> Option<SpillSource> {
        if let Some(v) = self.outside.get(&fid).and_then(|m| m.get(&(row, col))) {
            return Some(SpillSource::Value(v.clone()));
        }
        let h = self.holed.get(&fid)?;
        let rect = self.active.get(&fid)?;
        if let Some(v) = h.frozen.get(&(row, col)) {
            return Some(SpillSource::Value(v.clone()));
        }
        let w = rect.cols();
        let at = |k: u32| SpillSource::At(rect.r0 + k / w, rect.c0 + k % w);
        if let Some(k) = h.live.iter().position(|&x| x == (row, col)) {
            return Some(at(k as u32));
        }
        if h.fresh.contains(&(row, col)) {
            let p = (row - rect.r0) * w + (col - rect.c0);
            return Some(if (p as usize) < h.live.len() {
                at(p)
            } else {
                SpillSource::Zero
            });
        }
        None
    }
    pub fn blocked_rect(&self, fid: FormulaId) -> Option<Rect> {
        self.blocked.get(&fid).copied()
    }

    pub fn active_overlapping(&self, rect: Rect) -> bool {
        self.active.values().any(|r| r.intersects(&rect))
    }

    pub fn is_blocked(&self, fid: FormulaId) -> bool {
        self.blocked.contains_key(&fid)
    }

    pub fn active_ids(&self) -> Vec<FormulaId> {
        self.active.keys().copied().collect()
    }

    pub fn active_rect(&self, fid: FormulaId) -> Option<Rect> {
        self.active.get(&fid).copied()
    }

    #[inline]
    pub fn owner_of(&self, row: u32, col: u32) -> Option<FormulaId> {
        if self.active.is_empty() {
            return None;
        }
        let p = AABB::from_point([row as i64, col as i64]);
        let shown = self
            .tree
            .locate_in_envelope_intersecting(&p)
            .map(|e| e.data)
            .filter(|&f| !self.is_hole(f, row, col));
        let held = self
            .outside
            .iter()
            .filter(|(f, m)| self.active.contains_key(*f) && m.contains_key(&(row, col)))
            .map(|(f, _)| *f);
        shown.chain(held).min()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.active.is_empty()
    }

    #[inline]
    pub fn intersecting(&self, rect: &Rect) -> Vec<(FormulaId, Rect)> {
        if self.active.is_empty() {
            return Vec::new();
        }
        let env = AABB::from_corners(
            [rect.r0 as i64, rect.c0 as i64],
            [rect.r1 as i64, rect.c1 as i64],
        );
        let mut v: Vec<_> = self
            .tree
            .locate_in_envelope_intersecting(&env)
            .map(|e| (e.data, self.active[&e.data]))
            .collect();
        v.sort_unstable_by_key(|(f, _)| *f);
        v
    }

    pub fn anchors_wanting(&self, row: u32, col: u32) -> Vec<FormulaId> {
        self.active
            .iter()
            .chain(self.blocked.iter())
            .filter(|(_, r)| r.contains(row, col))
            .map(|(f, _)| *f)
            .collect()
    }

    pub fn anchors_wanting_rect(&self, rect: &Rect) -> Vec<FormulaId> {
        self.active
            .iter()
            .chain(self.blocked.iter())
            .filter(|(_, r)| r.intersects(rect))
            .map(|(f, _)| *f)
            .collect()
    }

    #[inline]
    pub fn bounds(&self) -> Option<Rect> {
        if self.active.is_empty() {
            return None;
        }
        let e = self.tree.root().envelope();
        let (lo, hi) = (e.lower(), e.upper());
        Some(Rect::new(
            lo[0] as u32,
            lo[1] as u32,
            hi[0] as u32,
            hi[1] as u32,
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn overlap_is_noted_until_the_index_is_empty() {
        let mut ix = SpillIndex::default();
        let (a, b) = (Rect::new(0, 0, 2, 0), Rect::new(0, 1, 0, 3));
        ix.set_active_alone(1, a);
        ix.set_active_alone(2, b);
        assert!(ix.alone(1, &a) && ix.alone(2, &b));
        assert!(!ix.alone(1, &b), "not its area");

        ix.set_active(3, Rect::new(0, 0, 1, 1));
        assert!(!ix.alone(1, &a) && !ix.any_intersecting_except(&Rect::new(5, 5, 6, 6), 1));
        assert!(ix.any_intersecting_except(&a, 1));
        ix.drop_active(3);
        assert!(
            !ix.alone(1, &a),
            "an overlap stays noted while spills are active"
        );
        ix.remove(1);
        ix.remove(2);
        ix.set_active_alone(1, a);
        assert!(
            ix.alone(1, &a),
            "cleared once the index held no active spill"
        );

        ix.set_active(4, Rect::new(9, 9, 9, 10));
        assert!(ix.alone(1, &a) && ix.alone(4, &Rect::new(9, 9, 9, 10)));
    }
}
