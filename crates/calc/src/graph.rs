use std::collections::BTreeMap;

use rstar::primitives::{GeomWithData, Rectangle};
use rstar::{RTree, AABB};
use rustc_hash::{FxHashMap, FxHashSet};
use smallvec::SmallVec;

use crate::eval::refs::resolve_rect;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::Text;
use xlcalc_formula::formula::{walk, Formula, Node, SheetRef};
use xlcalc_model::workbook::precs::Prec;
use xlcalc_model::workbook::precs::Precs;
use xlcalc_model::workbook::FormulaId;

#[derive(Default)]
struct CellReaders {
    map: BTreeMap<(u32, u32), PointReaders>,

    segs: Vec<(u32, i64)>,
}

const MAX_SEGS: usize = 12;

impl CellReaders {
    fn to_logical(&self, base: u32) -> u32 {
        let off = self
            .segs
            .iter()
            .rev()
            .find(|s| s.0 <= base)
            .map_or(0, |s| s.1);
        (base as i64 + off) as u32
    }

    fn to_base(&self, logical: u32) -> Option<u32> {
        let l = logical as i64;
        let mut found = None;
        for (i, &(bs, off)) in self.segs.iter().enumerate() {
            if bs as i64 + off > l {
                break;
            }
            found = Some((i, off));
        }
        let Some((i, off)) = found else {
            return self.segs.is_empty().then_some(logical);
        };
        let b = l - off;
        let end = self.segs.get(i + 1).map_or(i64::MAX, |s| s.0 as i64);
        (b < end).then_some(b as u32)
    }

    fn fold(&mut self) {
        if self.segs.is_empty() {
            return;
        }
        let all: Vec<_> = std::mem::take(&mut self.map)
            .into_iter()
            .map(|((r, c), v)| ((self.to_logical(r), c), v))
            .collect();
        self.segs.clear();
        self.map = all.into_iter().collect();
    }

    fn get(&self, r: u32, c: u32) -> Option<&PointReaders> {
        self.map.get(&(self.to_base(r)?, c))
    }

    fn entry(&mut self, r: u32, c: u32) -> &mut PointReaders {
        let b = match self.to_base(r) {
            Some(b) => b,
            None => {
                self.fold();
                r
            }
        };
        self.map.entry((b, c)).or_default()
    }

    fn remove_reader(&mut self, r: u32, c: u32, fid: FormulaId) {
        let Some(b) = self.to_base(r) else {
            return;
        };
        if let std::collections::btree_map::Entry::Occupied(mut e) = self.map.entry((b, c)) {
            e.get_mut().remove(fid);
            if e.get().is_empty() {
                e.remove();
            }
        }
    }

    fn iter(&self) -> impl Iterator<Item = ((u32, u32), &PointReaders)> + '_ {
        self.map
            .iter()
            .map(|(&(r, c), v)| ((self.to_logical(r), c), v))
    }

    fn in_rect(&self, r0: u32, r1: u32, c0: u32, c1: u32, mut f: impl FnMut(&PointReaders)) {
        let mut stretch = |lo: i64, hi: i64| {
            if lo > hi {
                return;
            }
            for (&(_, c), v) in self.map.range((lo as u32, 0)..=(hi as u32, u32::MAX)) {
                if c >= c0 && c <= c1 {
                    f(v);
                }
            }
        };
        if self.segs.is_empty() {
            return stretch(r0 as i64, r1 as i64);
        }
        for (i, &(bs, off)) in self.segs.iter().enumerate() {
            let end = self.segs.get(i + 1).map_or(i64::MAX, |s| s.0 as i64);
            stretch(
                (r0 as i64 - off).max(bs as i64),
                (r1 as i64 - off).min(end - 1),
            );
        }
    }

    fn remap_rows(&mut self, to: &dyn Fn(u32) -> u32) {
        self.fold();
        let all: Vec<_> = std::mem::take(&mut self.map)
            .into_iter()
            .map(|((r, c), v)| ((to(r), c), v))
            .collect();
        self.map = all.into_iter().collect();
    }

    fn shift_rows(&mut self, first: u32, delta: i64) {
        if self.segs.is_empty() {
            self.segs.push((0, 0));
        }

        let l = first as i64;
        let i = self
            .segs
            .partition_point(|s| s.0 as i64 + s.1 <= l)
            .saturating_sub(1);
        let (bs, off) = self.segs[i];
        let end = self.segs.get(i + 1).map_or(i64::MAX, |s| s.0 as i64);

        let b = (l - off).max(bs as i64).min(end) as u32;
        let at = self.segs.partition_point(|s| s.0 < b);
        if self.segs.get(at).is_none_or(|s| s.0 != b) {
            let off = self.segs[at - 1].1;
            self.segs.insert(at, (b, off));
        }
        for seg in &mut self.segs[at..] {
            seg.1 += delta;
        }

        let start = |s: &(u32, i64)| s.0 as i64 + s.1;
        if at > 0 && start(&self.segs[at - 1]) > start(&self.segs[at]) {
            self.fold();
            return;
        }
        if self.segs.len() > MAX_SEGS {
            self.fold();
        }
    }
}

type RangeEntry = GeomWithData<Rectangle<[i64; 2]>, u32>;

#[cfg(test)]
fn rect_geom(r: &Rect) -> Rectangle<[i64; 2]> {
    Rectangle::from_corners([r.r0 as i64, r.c0 as i64], [r.r1 as i64, r.c1 as i64])
}

#[derive(Default)]
struct Readers {
    by_seq: BTreeMap<u64, FormulaId>,
    seq_of: FxHashMap<FormulaId, u64>,
    next: u64,
}

impl Readers {
    fn insert(&mut self, fid: FormulaId) {
        if let std::collections::hash_map::Entry::Vacant(e) = self.seq_of.entry(fid) {
            e.insert(self.next);
            self.by_seq.insert(self.next, fid);
            self.next += 1;
        }
    }

    fn remove(&mut self, fid: FormulaId) {
        if let Some(q) = self.seq_of.remove(&fid) {
            self.by_seq.remove(&q);
        }
    }
}

enum PointReaders {
    Few(SmallVec<[FormulaId; 2]>),
    Many(Box<Readers>),
}

const MANY: usize = 16;

impl Default for PointReaders {
    fn default() -> Self {
        PointReaders::Few(SmallVec::new())
    }
}

impl PointReaders {
    fn insert(&mut self, fid: FormulaId) {
        match self {
            PointReaders::Few(v) => {
                if v.contains(&fid) {
                    return;
                }
                if v.len() < MANY {
                    v.push(fid);
                    return;
                }
                let mut r = Readers::default();
                for f in v.iter() {
                    r.insert(*f);
                }
                r.insert(fid);
                *self = PointReaders::Many(Box::new(r));
            }
            PointReaders::Many(r) => r.insert(fid),
        }
    }

    fn remove(&mut self, fid: FormulaId) {
        match self {
            PointReaders::Few(v) => v.retain(|f| *f != fid),
            PointReaders::Many(r) => r.remove(fid),
        }
    }

    fn is_empty(&self) -> bool {
        match self {
            PointReaders::Few(v) => v.is_empty(),
            PointReaders::Many(r) => r.seq_of.is_empty(),
        }
    }

    fn extend_into(&self, out: &mut Vec<FormulaId>) {
        match self {
            PointReaders::Few(v) => out.extend_from_slice(v),
            PointReaders::Many(r) => out.extend(r.by_seq.values().copied()),
        }
    }
}

#[derive(Default)]
struct AxisTags {
    single: FxHashMap<u32, Readers>,
    multi: BTreeMap<(u32, u32), Readers>,
}

impl AxisTags {
    fn add(&mut self, lo: u32, hi: u32, fid: FormulaId) {
        if lo == hi {
            self.single.entry(lo).or_default().insert(fid);
        } else {
            self.multi.entry((lo, hi)).or_default().insert(fid);
        }
    }

    fn remove(&mut self, lo: u32, hi: u32, fid: FormulaId) {
        if lo == hi {
            if let Some(g) = self.single.get_mut(&lo) {
                g.remove(fid);
                if g.seq_of.is_empty() {
                    self.single.remove(&lo);
                }
            }
        } else if let Some(g) = self.multi.get_mut(&(lo, hi)) {
            g.remove(fid);
            if g.seq_of.is_empty() {
                self.multi.remove(&(lo, hi));
            }
        }
    }

    fn query(&self, lo: u32, hi: u32, out: &mut Vec<FormulaId>) {
        if u64::from(hi - lo) < self.single.len() as u64 {
            for l in lo..=hi {
                if let Some(g) = self.single.get(&l) {
                    out.extend(g.by_seq.values().copied());
                }
            }
        } else {
            for (&l, g) in &self.single {
                if l >= lo && l <= hi {
                    out.extend(g.by_seq.values().copied());
                }
            }
        }
        for (&(a, b), g) in &self.multi {
            if a <= hi && b >= lo {
                out.extend(g.by_seq.values().copied());
            }
        }
    }

    fn spans(&self) -> impl Iterator<Item = (u32, u32)> + '_ {
        self.single
            .keys()
            .map(|&l| (l, l))
            .chain(self.multi.keys().copied())
    }
}

#[derive(Default)]
struct LineTags {
    cols: AxisTags,
    rows: AxisTags,
}

enum Shape {
    Cols(u32, u32),
    Rows(u32, u32),
    Area,
}

fn shape_of(r: &Rect) -> Shape {
    if r.r0 == 0 && r.r1 == MAX_ROWS - 1 {
        Shape::Cols(r.c0, r.c1)
    } else if r.c0 == 0 && r.c1 == MAX_COLS - 1 {
        Shape::Rows(r.r0, r.r1)
    } else {
        Shape::Area
    }
}

enum RectReaders {
    One(FormulaId, u32),
    Many(Box<ManyRectReaders>),
}

#[derive(Default)]
struct ManyRectReaders {
    by_seq: BTreeMap<u64, FormulaId>,
    seq_of: FxHashMap<FormulaId, (u64, u32)>,
    next: u64,
}

impl ManyRectReaders {
    fn insert(&mut self, fid: FormulaId, times: u32) {
        match self.seq_of.entry(fid) {
            std::collections::hash_map::Entry::Occupied(mut e) => e.get_mut().1 += times,
            std::collections::hash_map::Entry::Vacant(e) => {
                e.insert((self.next, times));
                self.by_seq.insert(self.next, fid);
                self.next += 1;
            }
        }
    }
}

impl RectReaders {
    fn insert(&mut self, fid: FormulaId) {
        match self {
            RectReaders::One(f, n) if *n == 0 || *f == fid => {
                *f = fid;
                *n += 1;
            }
            RectReaders::One(f, n) => {
                let mut m = ManyRectReaders::default();
                m.insert(*f, *n);
                m.insert(fid, 1);
                *self = RectReaders::Many(Box::new(m));
            }
            RectReaders::Many(m) => m.insert(fid, 1),
        }
    }

    fn remove(&mut self, fid: FormulaId) {
        match self {
            RectReaders::One(f, n) => {
                if *f == fid && *n > 0 {
                    *n -= 1;
                }
            }
            RectReaders::Many(m) => {
                if let Some((q, n)) = m.seq_of.get_mut(&fid) {
                    if *n > 1 {
                        *n -= 1;
                    } else {
                        let q = *q;
                        m.seq_of.remove(&fid);
                        m.by_seq.remove(&q);
                    }
                }
            }
        }
    }

    fn is_empty(&self) -> bool {
        match self {
            RectReaders::One(_, n) => *n == 0,
            RectReaders::Many(m) => m.seq_of.is_empty(),
        }
    }

    fn extend_into(&self, out: &mut Vec<FormulaId>) {
        match self {
            RectReaders::One(f, n) => {
                if *n > 0 {
                    out.push(*f);
                }
            }
            RectReaders::Many(m) => out.extend(m.by_seq.values().copied()),
        }
    }
}

#[derive(Default)]
struct RangeIndex {
    tree: RTree<RangeEntry>,
    by_rect: FxHashMap<(i64, i64, i64, i64), u32>,
    off: (i64, i64),
    slots: Vec<Option<(Rect, RectReaders)>>,
    free: Vec<u32>,

    stale: Vec<RangeEntry>,
}

struct StaleSlots<'a>(&'a [u64]);

impl rstar::SelectionFunction<RangeEntry> for StaleSlots<'_> {
    fn should_unpack_parent(&self, _: &AABB<[i64; 2]>) -> bool {
        true
    }

    fn should_unpack_leaf(&self, leaf: &RangeEntry) -> bool {
        let i = leaf.data as usize;
        self.0.get(i >> 6).is_some_and(|w| w & (1 << (i & 63)) != 0)
    }
}

impl RangeIndex {
    fn bkey(&self, r: &Rect) -> (i64, i64, i64, i64) {
        (
            r.r0 as i64 - self.off.0,
            r.c0 as i64 - self.off.1,
            r.r1 as i64 - self.off.0,
            r.c1 as i64 - self.off.1,
        )
    }

    fn bgeom(&self, r: &Rect) -> Rectangle<[i64; 2]> {
        let k = self.bkey(r);
        Rectangle::from_corners([k.0, k.1], [k.2, k.3])
    }

    fn add(&mut self, rect: &Rect, fid: FormulaId) {
        let key = self.bkey(rect);
        if let Some(&slot) = self.by_rect.get(&key) {
            if let Some((_, g)) = self.slots[slot as usize].as_mut() {
                g.insert(fid);
            }
            return;
        }
        let g = RectReaders::One(fid, 1);
        let slot = match self.free.pop() {
            Some(i) => {
                self.slots[i as usize] = Some((*rect, g));
                i
            }
            None => {
                self.slots.push(Some((*rect, g)));
                (self.slots.len() - 1) as u32
            }
        };
        self.by_rect.insert(key, slot);
        let geom = self.bgeom(rect);
        self.tree.insert(GeomWithData::new(geom, slot));
    }

    fn remove(&mut self, rect: &Rect, fid: FormulaId, batch: bool) {
        let key = self.bkey(rect);
        let Some(&slot) = self.by_rect.get(&key) else {
            return;
        };
        let Some((_, g)) = self.slots[slot as usize].as_mut() else {
            return;
        };
        g.remove(fid);
        if g.is_empty() {
            self.slots[slot as usize] = None;
            self.by_rect.remove(&key);
            let geom = self.bgeom(rect);
            if batch {
                self.stale.push(GeomWithData::new(geom, slot));
            } else {
                self.free.push(slot);
                self.tree.remove(&GeomWithData::new(geom, slot));
            }
        }
    }

    fn settle(&mut self) {
        if self.stale.is_empty() {
            return;
        }
        let stale = std::mem::take(&mut self.stale);
        if stale.len() <= 64 {
            for e in &stale {
                self.tree.remove(e);
            }
        } else {
            let mut bits = vec![0u64; self.slots.len().div_ceil(64)];
            for e in &stale {
                let i = e.data as usize;
                bits[i >> 6] |= 1 << (i & 63);
            }
            self.tree
                .drain_with_selection_function(StaleSlots(&bits))
                .for_each(drop);
        }
        self.free.extend(stale.iter().map(|e| e.data));
    }

    fn query(&self, env: &AABB<[i64; 2]>, out: &mut Vec<FormulaId>) {
        let [l0, l1] = env.lower();
        let [u0, u1] = env.upper();
        let env = AABB::from_corners(
            [l0 - self.off.0, l1 - self.off.1],
            [u0 - self.off.0, u1 - self.off.1],
        );
        for e in self.tree.locate_in_envelope_intersecting(&env) {
            if let Some((_, g)) = self.slots[e.data as usize].as_ref() {
                g.extend_into(out);
            }
        }
    }

    fn rects(&self) -> impl Iterator<Item = Rect> + '_ {
        self.slots.iter().flatten().map(|(r, _)| *r)
    }

    fn remap_rows(&mut self, to: &dyn Fn(u32) -> u32) {
        let mut any = false;
        for (r, _) in self.slots.iter_mut().flatten() {
            let (a, b) = (to(r.r0), to(r.r1));
            any |= a != r.r0 || b != r.r1;
            (r.r0, r.r1) = (a, b);
        }
        if !any {
            return;
        }

        self.by_rect.clear();
        let mut all: Vec<RangeEntry> = Vec::new();
        for (i, s) in self.slots.iter().enumerate() {
            if let Some((r, _)) = s {
                self.by_rect.insert(self.bkey(r), i as u32);
                all.push(GeomWithData::new(self.bgeom(r), i as u32));
            }
        }
        self.tree = RTree::bulk_load(all);
    }

    fn unmoved_reaching(&self, rows: bool, first: u32, limit: Option<(u32, u32)>) -> Vec<Rect> {
        self.slots
            .iter()
            .flatten()
            .map(|(r, _)| *r)
            .filter(|r| {
                let (start, end, a, b) = if rows {
                    (r.r0, r.r1, r.c0, r.c1)
                } else {
                    (r.c0, r.c1, r.r0, r.r1)
                };
                let (inside, meets) = limit.map_or((true, true), |(l0, l1)| {
                    (l0 <= a && b <= l1, a <= l1 && b >= l0)
                });
                let moved = inside && start >= first;
                !moved && end >= first && meets
            })
            .collect()
    }

    fn shift(&mut self, rows: bool, first: u32, delta: i64, limit: Option<(u32, u32)>) {
        let start = |r: &Rect| if rows { r.r0 } else { r.c0 };
        let end = |r: &Rect| if rows { r.r1 } else { r.c1 };

        let in_band = |r: &Rect| {
            limit.is_none_or(|(l0, l1)| {
                let (a, b) = if rows { (r.c0, r.c1) } else { (r.r0, r.r1) };
                l0 <= a && b <= l1
            })
        };
        let to = |v: u32| (v as i64 + delta) as u32;
        let moved: Vec<u32> = self
            .slots
            .iter()
            .enumerate()
            .filter_map(|(i, s)| {
                let (r, _) = s.as_ref()?;
                if !in_band(r) {
                    return None;
                }

                debug_assert!(
                    limit.is_some() || start(r) >= first || end(r) < first,
                    "a registered range {r:?} straddles the edit at {first} (rows {rows})"
                );
                (start(r) >= first).then_some(i as u32)
            })
            .collect();
        if moved.is_empty() {
            return;
        }
        let live = self.slots.iter().flatten().count();
        let to_rect = |r: &mut Rect| {
            if rows {
                (r.r0, r.r1) = (to(r.r0), to(r.r1));
            } else {
                (r.c0, r.c1) = (to(r.c0), to(r.c1));
            }
        };
        if moved.len() == live {
            for &i in &moved {
                to_rect(&mut self.slots[i as usize].as_mut().unwrap().0);
            }
            if rows {
                self.off.0 += delta;
            } else {
                self.off.1 += delta;
            }
            return;
        }
        let few = moved.len() <= 32;
        for &i in &moved {
            let (r, _) = self.slots[i as usize].as_ref().unwrap();
            let old = *r;
            let key = self.bkey(&old);
            self.by_rect.remove(&key);
            if few {
                let geom = self.bgeom(&old);
                self.tree.remove(&GeomWithData::new(geom, i));
            }
        }
        for &i in &moved {
            to_rect(&mut self.slots[i as usize].as_mut().unwrap().0);
            let new = self.slots[i as usize].as_ref().unwrap().0;
            let key = self.bkey(&new);
            self.by_rect.insert(key, i);
            if few {
                let geom = self.bgeom(&new);
                self.tree.insert(GeomWithData::new(geom, i));
            }
        }
        if !few {
            let all: Vec<RangeEntry> = self
                .slots
                .iter()
                .enumerate()
                .filter_map(|(i, s)| {
                    s.as_ref()
                        .map(|(r, _)| GeomWithData::new(self.bgeom(r), i as u32))
                })
                .collect();
            self.tree = RTree::bulk_load(all);
        }
    }
}

#[derive(Default)]
pub struct DepGraph {
    shuffle: std::sync::atomic::AtomicU64,

    epoch: u64,
    points: FxHashMap<SheetId, CellReaders>,
    lines: FxHashMap<SheetId, LineTags>,
    ranges: FxHashMap<SheetId, RangeIndex>,
    names: FxHashMap<Text, FxHashSet<FormulaId>>,

    log: Option<ChangeLog>,

    batch: bool,
}

#[derive(Clone, Copy, Debug)]
pub enum LogEvent {
    Touch(SheetId, Rect),

    Shift(SheetId, bool, u32, i64, Option<(u32, u32)>),
}

#[derive(Debug)]
pub struct ChangeLog {
    pub from: u64,
    pub events: Vec<LogEvent>,
    pub overflow: bool,
}

const LOG_MAX: usize = 48;

impl DepGraph {
    pub fn begin_log(&mut self) {
        self.log = Some(ChangeLog {
            from: self.epoch,
            events: Vec::new(),
            overflow: false,
        });
    }

    pub fn take_log(&mut self) -> Option<ChangeLog> {
        self.log.take()
    }

    fn note(&mut self, ev: Option<LogEvent>) {
        if let Some(l) = &mut self.log {
            match ev {
                Some(ev) if !l.overflow && l.events.len() < LOG_MAX => l.events.push(ev),
                _ => {
                    l.overflow = true;
                    l.events = Vec::new();
                }
            }
        }
    }

    fn note_precs(&mut self, precs: &[Prec]) {
        if self.log.is_none() {
            return;
        }
        for p in precs {
            match p {
                xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => {
                    self.note(Some(LogEvent::Touch(*s, Rect::new(*r, *c, *r, *c))))
                }
                xlcalc_model::workbook::precs::Prec::Range(s, rect) => {
                    self.note(Some(LogEvent::Touch(*s, *rect)))
                }

                xlcalc_model::workbook::precs::Prec::Name(_) => {}
            }
        }
    }

    pub fn epoch(&self) -> u64 {
        self.epoch
    }

    pub fn add(&mut self, fid: FormulaId, precs: &[Prec]) {
        self.epoch += 1;
        self.note_precs(precs);
        for p in precs {
            self.add_one(fid, p);
        }
    }

    fn add_one(&mut self, fid: FormulaId, p: &Prec) {
        match p {
            xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => {
                self.points.entry(*s).or_default().entry(*r, *c).insert(fid);
            }
            xlcalc_model::workbook::precs::Prec::Range(s, rect) => match shape_of(rect) {
                Shape::Cols(a, b) => self.lines.entry(*s).or_default().cols.add(a, b, fid),
                Shape::Rows(a, b) => self.lines.entry(*s).or_default().rows.add(a, b, fid),
                Shape::Area => {
                    self.ranges.entry(*s).or_default().add(rect, fid);
                }
            },
            xlcalc_model::workbook::precs::Prec::Name(k) => {
                self.names.entry(k.clone()).or_default().insert(fid);
            }
        }
    }

    pub fn add_many<'a>(&mut self, items: impl IntoIterator<Item = (FormulaId, &'a [Prec])>) {
        if self.log.is_some() {
            for (fid, precs) in items {
                self.add(fid, precs);
            }
            return;
        }
        let mut fresh: FxHashMap<SheetId, Vec<(u32, u32, FormulaId)>> = FxHashMap::default();
        for (fid, precs) in items {
            self.epoch += 1;
            for p in precs {
                if let xlcalc_model::workbook::precs::Prec::Cell(s, r, c) = p {
                    if let Some(v) = fresh.get_mut(s) {
                        v.push((*r, *c, fid));
                        continue;
                    }
                    if self
                        .points
                        .get(s)
                        .is_none_or(|m| m.map.is_empty() && m.segs.is_empty())
                    {
                        fresh.insert(*s, vec![(*r, *c, fid)]);
                        continue;
                    }
                }
                self.add_one(fid, p);
            }
        }
        for (s, mut cells) in fresh {
            if !cells.is_sorted_by_key(|&(r, c, _)| (r, c)) {
                cells.sort_by_key(|&(r, c, _)| (r, c));
            }
            let mut laid: Vec<((u32, u32), PointReaders)> = Vec::with_capacity(cells.len());
            for (r, c, fid) in cells {
                match laid.last_mut() {
                    Some((k, v)) if *k == (r, c) => v.insert(fid),
                    _ => {
                        let mut v = PointReaders::default();
                        v.insert(fid);
                        laid.push(((r, c), v));
                    }
                }
            }
            self.points.entry(s).or_default().map = laid.into_iter().collect();
        }
    }

    pub fn remove(&mut self, fid: FormulaId, precs: &[Prec]) {
        self.epoch += 1;
        self.note_precs(precs);
        for p in precs {
            match p {
                xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => {
                    if let Some(m) = self.points.get_mut(s) {
                        m.remove_reader(*r, *c, fid);
                    }
                }
                xlcalc_model::workbook::precs::Prec::Range(s, rect) => match shape_of(rect) {
                    Shape::Cols(a, b) => {
                        if let Some(t) = self.lines.get_mut(s) {
                            t.cols.remove(a, b, fid);
                        }
                    }
                    Shape::Rows(a, b) => {
                        if let Some(t) = self.lines.get_mut(s) {
                            t.rows.remove(a, b, fid);
                        }
                    }
                    Shape::Area => {
                        if let Some(t) = self.ranges.get_mut(s) {
                            t.remove(rect, fid, self.batch);
                        }
                    }
                },
                xlcalc_model::workbook::precs::Prec::Name(k) => {
                    if let Some(set) = self.names.get_mut(k) {
                        set.remove(&fid);
                    }
                }
            }
        }
    }

    pub fn begin_removals(&mut self) {
        self.batch = true;
    }

    pub fn end_removals(&mut self) {
        self.batch = false;
        for t in self.ranges.values_mut() {
            t.settle();
        }
    }

    pub fn shift_points(
        &mut self,
        sheet: SheetId,
        rows: bool,
        first: u32,
        delta: i64,
        limit: Option<(u32, u32)>,
    ) {
        self.epoch += 1;
        self.note(Some(LogEvent::Shift(sheet, rows, first, delta, limit)));
        let Some(m) = self.points.get_mut(&sheet) else {
            return;
        };

        let whole = limit.is_none_or(|(l0, l1)| m.map.keys().all(|&(_, c)| l0 <= c && c <= l1));
        if rows && whole {
            m.shift_rows(first, delta);
            return;
        }
        m.fold();
        let m = &mut m.map;
        let to = |v: u32| (v as i64 + delta) as u32;
        let in_band = |v: u32| limit.is_none_or(|(l0, l1)| l0 <= v && v <= l1);
        let mut all: Vec<_> = std::mem::take(m)
            .into_iter()
            .map(|((r, c), v)| {
                if rows {
                    ((if r >= first && in_band(c) { to(r) } else { r }, c), v)
                } else {
                    ((r, if c >= first && in_band(r) { to(c) } else { c }), v)
                }
            })
            .collect();
        all.sort_unstable_by_key(|(k, _)| *k);
        *m = all.into_iter().collect();
    }

    pub fn remap_rows(&mut self, sheet: SheetId, to: &dyn Fn(u32) -> u32) {
        self.epoch += 1;
        self.note(None);
        if let Some(m) = self.points.get_mut(&sheet) {
            m.remap_rows(to);
        }
        if let Some(ix) = self.ranges.get_mut(&sheet) {
            ix.remap_rows(to);
        }
    }

    pub fn shift_areas(
        &mut self,
        sheet: SheetId,
        rows: bool,
        first: u32,
        delta: i64,
        limit: Option<(u32, u32)>,
    ) {
        self.epoch += 1;

        let paired = self.log.as_ref().is_some_and(|l| {
            matches!(l.events.last(), Some(LogEvent::Shift(s, r, f, d, lim))
                if (*s, *r, *f, *d, *lim) == (sheet, rows, first, delta, limit))
        });
        if !paired {
            self.note(None);
        } else {
            let mut stay: Vec<Rect> = self
                .ranges
                .get(&sheet)
                .map(|ix| ix.unmoved_reaching(rows, first, limit))
                .unwrap_or_default();
            if let Some(t) = self.lines.get(&sheet) {
                let tags = if rows { &t.rows } else { &t.cols };
                stay.extend(tags.spans().filter(|&(_, b)| b >= first).map(|(a, b)| {
                    if rows {
                        Rect::new(a, 0, b, MAX_COLS - 1)
                    } else {
                        Rect::new(0, a, MAX_ROWS - 1, b)
                    }
                }));
            }
            if let Some(l) = &mut self.log {
                if l.events.len() + 2 * stay.len() > LOG_MAX {
                    l.overflow = true;
                    l.events = Vec::new();
                } else if !stay.is_empty() {
                    let shift = l.events.pop().expect("the paired shift");
                    l.events
                        .extend(stay.iter().map(|r| LogEvent::Touch(sheet, *r)));
                    l.events.push(shift);
                    l.events
                        .extend(stay.iter().map(|r| LogEvent::Touch(sheet, *r)));
                }
            }
        }
        if let Some(ix) = self.ranges.get_mut(&sheet) {
            ix.shift(rows, first, delta, limit);
        }
    }

    pub fn read_rects(&self, sheet: SheetId) -> Vec<Rect> {
        let mut out: Vec<Rect> = Vec::new();
        if let Some(m) = self.points.get(&sheet) {
            out.extend(m.iter().map(|((r, c), _)| Rect::new(r, c, r, c)));
        }
        if let Some(t) = self.ranges.get(&sheet) {
            out.extend(t.rects());
        }
        if let Some(t) = self.lines.get(&sheet) {
            out.extend(
                t.cols
                    .spans()
                    .map(|(a, b)| Rect::new(0, a, MAX_ROWS - 1, b)),
            );
            out.extend(
                t.rows
                    .spans()
                    .map(|(a, b)| Rect::new(a, 0, b, MAX_COLS - 1)),
            );
        }
        out
    }

    pub fn set_shuffle(&self, seed: Option<u64>) {
        self.shuffle.store(
            seed.map_or(0, |s| s | 1),
            std::sync::atomic::Ordering::Relaxed,
        );
    }

    fn shuffle_tail(&self, out: &mut [FormulaId], start: usize) {
        use std::sync::atomic::Ordering::Relaxed;
        let mut x = self.shuffle.load(Relaxed);
        if x == 0 {
            return;
        }
        let tail = &mut out[start..];
        for i in (1..tail.len()).rev() {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            tail.swap(i, (x % (i as u64 + 1)) as usize);
        }
        self.shuffle.store(x, Relaxed);
    }

    pub fn dependents_of_cell(&self, sheet: SheetId, row: u32, col: u32, out: &mut Vec<FormulaId>) {
        let start = out.len();
        self.dependents_of_cell_raw(sheet, row, col, out);
        self.shuffle_tail(out, start);
    }

    fn dependents_of_cell_raw(&self, sheet: SheetId, row: u32, col: u32, out: &mut Vec<FormulaId>) {
        if let Some(m) = self.points.get(&sheet) {
            if let Some(v) = m.get(row, col) {
                v.extend_into(out);
            }
        }
        if let Some(t) = self.ranges.get(&sheet) {
            let p = AABB::from_point([row as i64, col as i64]);
            t.query(&p, out);
        }
        if let Some(t) = self.lines.get(&sheet) {
            t.cols.query(col, col, out);
            t.rows.query(row, row, out);
        }
    }

    pub fn dependents_of_rect(&self, sheet: SheetId, rect: &Rect, out: &mut Vec<FormulaId>) {
        let start = out.len();
        self.dependents_of_rect_raw(sheet, rect, out);
        self.shuffle_tail(out, start);
    }

    fn dependents_of_rect_raw(&self, sheet: SheetId, rect: &Rect, out: &mut Vec<FormulaId>) {
        if let Some(m) = self.points.get(&sheet) {
            m.in_rect(rect.r0, rect.r1, rect.c0, rect.c1, |v| v.extend_into(out));
        }
        if let Some(t) = self.ranges.get(&sheet) {
            let env = AABB::from_corners(
                [rect.r0 as i64, rect.c0 as i64],
                [rect.r1 as i64, rect.c1 as i64],
            );
            t.query(&env, out);
        }
        if let Some(t) = self.lines.get(&sheet) {
            t.cols.query(rect.c0, rect.c1, out);
            t.rows.query(rect.r0, rect.r1, out);
        }
    }

    pub fn name_keys(&self) -> impl Iterator<Item = &Text> {
        self.names
            .iter()
            .filter(|(_, s)| !s.is_empty())
            .map(|(k, _)| k)
    }

    pub fn name_seen(&self, key: &str) -> bool {
        self.names
            .contains_key(xlcalc_core::text::name_key(key).as_str())
    }

    pub fn contents(&self) -> std::collections::BTreeSet<(String, FormulaId)> {
        let mut out = std::collections::BTreeSet::new();
        for (s, m) in &self.points {
            for ((r, c), v) in m.iter() {
                let mut fs = Vec::new();
                v.extend_into(&mut fs);
                out.extend(fs.into_iter().map(|f| (format!("P{s:?}/{r}/{c}"), f)));
            }
        }
        for (s, t) in &self.ranges {
            for (r, g) in t.slots.iter().flatten() {
                let (lo, hi) = ([r.r0 as i64, r.c0 as i64], [r.r1 as i64, r.c1 as i64]);
                let mut fs = Vec::new();
                g.extend_into(&mut fs);
                out.extend(fs.into_iter().map(|f| (format!("R{s:?}/{lo:?}/{hi:?}"), f)));
            }
        }
        for (s, t) in &self.lines {
            for (tag, axis) in [("C", &t.cols), ("W", &t.rows)] {
                for (l, g) in &axis.single {
                    out.extend(g.seq_of.keys().map(|f| (format!("{tag}{s:?}/{l}/{l}"), *f)));
                }
                for ((a, b), g) in &axis.multi {
                    out.extend(g.seq_of.keys().map(|f| (format!("{tag}{s:?}/{a}/{b}"), *f)));
                }
            }
        }
        for (k, set) in &self.names {
            out.extend(set.iter().map(|f| (format!("N{k}"), *f)));
        }
        out
    }

    pub fn fresh(&self) -> DepGraph {
        DepGraph {
            epoch: self.epoch + 1,
            names: self
                .names
                .keys()
                .map(|k| (k.clone(), FxHashSet::default()))
                .collect(),
            ..DepGraph::default()
        }
    }

    pub fn dependents_of_name(&self, key: &str, out: &mut Vec<FormulaId>) {
        if let Some(set) = self.names.get(xlcalc_core::text::name_key(key).as_str()) {
            out.extend(set.iter().copied());
        }
    }
}

pub fn collect_precedents(
    wb: crate::host::BookRef<'_>,
    formula: &Formula,
    host: CellAddr,
) -> Precs {
    collect_precedents_with(wb, formula, host, false)
}

pub fn collect_precedents_scan(
    wb: crate::host::BookRef<'_>,
    formula: &Formula,
    host: CellAddr,
) -> Precs {
    collect_precedents_with(wb, formula, host, true)
}

fn collect_precedents_with(
    wb: crate::host::BookRef<'_>,
    formula: &Formula,
    host: CellAddr,
    scan: bool,
) -> Precs {
    let mut out = xlcalc_model::workbook::precs::Precs::new();
    let mut seen_names: SmallVec<[Text; 4]> = SmallVec::new();

    if xlcalc_model::datatable::is_table_formula(formula) {
        if let Node::Func { args, .. } = &formula.root {
            for a in args.iter().skip(2) {
                collect_node(wb, a, host, false, scan, &mut out, &mut seen_names);
            }
            return out;
        }
    }

    if wb
        .model
        .sheet(host.sheet)
        .is_some_and(|s| s.kind.is_macro())
    {
        let mut command = false;
        xlcalc_formula::formula::walk(&formula.root, &mut |n| {
            if let Node::NamedCall { key, .. } = n {
                command |= key.as_ref() == "IF" || xlcalc_formula::meta::XLM_ONLY.contains(&&**key);
            }
        });
        if command {
            return out;
        }
    }
    if !scan && !wb.calc.options.no_fast_write {
        if let Some(refs) = formula.summary.plain_refs(|| plain_refs(&formula.root)) {
            for (s, cref) in refs {
                if let Some(rect) = resolve_rect(cref, host, false) {
                    let s = s.unwrap_or(host.sheet);
                    out.push(if rect.is_cell() {
                        xlcalc_model::workbook::precs::Prec::Cell(s, rect.r0, rect.c0)
                    } else {
                        xlcalc_model::workbook::precs::Prec::Range(s, rect)
                    });
                }
            }
            return out;
        }
    }
    collect_node(
        wb,
        &formula.root,
        host,
        false,
        scan,
        &mut out,
        &mut seen_names,
    );
    out
}

fn plain_refs(root: &Node) -> Option<Box<[xlcalc_formula::refsum::PlainRef]>> {
    let mut refs = Vec::new();
    let mut plain = true;
    walk(root, &mut |n| match n {
        Node::Ref(sheet, cref) => match sheet {
            SheetRef::Current | SheetRef::Own => refs.push((None, *cref)),
            SheetRef::Sheet(id) => refs.push((Some(*id), *cref)),
            SheetRef::Span(..) | SheetRef::Missing(_) => plain = false,
        },
        Node::Binary(
            xlcalc_parser::ast::BinOp::Range | xlcalc_parser::ast::BinOp::Intersect,
            ..,
        )
        | Node::Name { .. }
        | Node::NamedCall { .. }
        | Node::StructRef { .. } => plain = false,
        Node::Func { id, .. }
            if matches!(crate::functions::def(*id).name, "SUMIF" | "AVERAGEIF") =>
        {
            plain = false
        }
        _ => {}
    });
    plain.then(|| refs.into_boxed_slice())
}

fn sheets_of(
    wb: crate::host::BookRef<'_>,
    sheet: &SheetRef,
    host: CellAddr,
) -> SmallVec<[SheetId; 1]> {
    match sheet {
        SheetRef::Current | SheetRef::Own => smallvec::smallvec![host.sheet],
        SheetRef::Sheet(id) => smallvec::smallvec![*id],
        SheetRef::Span(a, b) => {
            if a.0 >= xlcalc_formula::formula::EXT_BASE {
                wb.model.ext_span(*a, *b).into_iter().collect()
            } else {
                match (wb.model.sheet_position(*a), wb.model.sheet_position(*b)) {
                    (Some(x), Some(y)) => (x.min(y)..=x.max(y))
                        .map(|i| wb.model.sheet_at(i).id)
                        .collect(),
                    _ => SmallVec::new(),
                }
            }
        }
        SheetRef::Missing(_) => SmallVec::new(),
    }
}

pub fn plain_ref_rects(
    wb: crate::host::BookRef<'_>,
    formula: &Formula,
    host: CellAddr,
) -> Vec<(SheetId, Rect)> {
    let mut out = Vec::new();
    walk(&formula.root, &mut |n| match n {
        Node::Ref(sheet, cref) => {
            if let Some(rect) = resolve_rect(cref, host, false) {
                for s in sheets_of(wb, sheet, host) {
                    out.push((s, rect));
                }
            }
        }
        Node::Binary(xlcalc_parser::ast::BinOp::Range, a, b) => {
            if let (Node::Ref(sa, ca), Node::Ref(_, cb)) = (a.unwrap_ws(), b.unwrap_ws()) {
                if let (Some(ra), Some(rb)) =
                    (resolve_rect(ca, host, false), resolve_rect(cb, host, false))
                {
                    for s in sheets_of(wb, sa, host) {
                        out.push((s, ra.union_bounds(&rb)));
                    }
                }
            }
        }
        _ => {}
    });
    out
}

fn collect_node(
    wb: crate::host::BookRef<'_>,
    node: &Node,
    host: CellAddr,
    wrap: bool,
    scan: bool,
    out: &mut Precs,
    seen: &mut SmallVec<[Text; 4]>,
) {
    let mut skip: FxHashSet<*const Node> = FxHashSet::default();

    let mut plain: FxHashSet<*const Node> = FxHashSet::default();
    walk(node, &mut |n| match n {
        _ if scan && skip.contains(&(n as *const Node)) => {}
        Node::Binary(xlcalc_parser::ast::BinOp::Intersect, ..)
            if scan && !plain.contains(&(n as *const Node)) =>
        {
            match isect_pieces(wb, n, host, wrap) {
                Some(pieces) if !pieces.is_empty() => {
                    for (s, rect) in pieces {
                        out.push(if rect.is_cell() {
                            xlcalc_model::workbook::precs::Prec::Cell(s, rect.r0, rect.c0)
                        } else {
                            xlcalc_model::workbook::precs::Prec::Range(s, rect)
                        });
                    }
                    walk(n, &mut |d| {
                        skip.insert(d as *const Node);
                    });
                }
                Some(_) => walk(n, &mut |d| {
                    if matches!(d, Node::Binary(xlcalc_parser::ast::BinOp::Intersect, ..)) {
                        plain.insert(d as *const Node);
                    }
                }),
                None => {}
            }
        }
        Node::Ref(sheet, cref) => {
            if let Some(rect) = resolve_rect(cref, host, wrap) {
                for s in sheets_of(wb, sheet, host) {
                    out.push(if rect.is_cell() {
                        xlcalc_model::workbook::precs::Prec::Cell(s, rect.r0, rect.c0)
                    } else {
                        xlcalc_model::workbook::precs::Prec::Range(s, rect)
                    });
                }
            }
        }

        Node::Binary(xlcalc_parser::ast::BinOp::Range, a, b) => {
            if let (Node::Ref(sa, ca), Node::Ref(sb, cb)) = (a.unwrap_ws(), b.unwrap_ws()) {
                if let (Some(ra), Some(rb)) =
                    (resolve_rect(ca, host, wrap), resolve_rect(cb, host, wrap))
                {
                    let (xa, xb) = (sheets_of(wb, sa, host), sheets_of(wb, sb, host));
                    if xa == xb {
                        let rect = ra.union_bounds(&rb);
                        for s in xa {
                            out.push(xlcalc_model::workbook::precs::Prec::Range(s, rect));
                        }
                    }
                }
            }
        }
        Node::Name { key, sheet, .. } => {
            name_precedents(wb, key, sheet.as_ref(), host, scan, out, seen);
        }
        Node::NamedCall { key, .. } => {
            name_precedents(wb, key, None, host, scan, out, seen);
        }

        Node::Func { id, args }
            if args.len() == 3
                && matches!(crate::functions::def(*id).name, "SUMIF" | "AVERAGEIF") =>
        {
            if let (Node::Ref(s0, c0), Node::Ref(s2, c2)) =
                (args[0].unwrap_ws(), args[2].unwrap_ws())
            {
                if let (Some(r0), Some(r2)) =
                    (resolve_rect(c0, host, wrap), resolve_rect(c2, host, wrap))
                {
                    let rect = Rect::new(
                        r2.r0,
                        r2.c0,
                        (r2.r0 + r0.rows() - 1).min(xlcalc_core::address::MAX_ROWS - 1),
                        (r2.c0 + r0.cols() - 1).min(xlcalc_core::address::MAX_COLS - 1),
                    );
                    let _ = s0;
                    for s in sheets_of(wb, s2, host) {
                        out.push(xlcalc_model::workbook::precs::Prec::Range(s, rect));
                    }
                }
            }
        }
        Node::StructRef { table, spec, .. } => {
            out.push(xlcalc_model::workbook::precs::Prec::Name(
                xlcalc_model::workbook::tables::table_dep_key(table),
            ));
            if let Ok(a) = crate::eval::refs::struct_rect(wb, table, spec, host) {
                out.push(if a.rect.is_cell() {
                    xlcalc_model::workbook::precs::Prec::Cell(a.sheet, a.rect.r0, a.rect.c0)
                } else {
                    xlcalc_model::workbook::precs::Prec::Range(a.sheet, a.rect)
                });
            }
        }
        _ => {}
    });
}

fn name_precedents(
    wb: crate::host::BookRef<'_>,
    key: &Text,
    sheet: Option<&SheetRef>,
    host: CellAddr,
    scan: bool,
    out: &mut Precs,
    seen: &mut SmallVec<[Text; 4]>,
) {
    if !out
        .iter()
        .any(|p| matches!(p, xlcalc_model::workbook::precs::Prec::Name(k) if k == key))
    {
        out.push(xlcalc_model::workbook::precs::Prec::Name(key.clone()));
    }
    if seen.contains(key) || seen.len() > 32 {
        return;
    }
    let def = match sheet {
        Some(s) => {
            let ids = sheets_of(wb, s, host);
            ids.first()
                .and_then(|id| wb.model.names.get(key, Some(*id)))
                .or_else(|| wb.model.names.get(key, None))
        }
        None => wb.model.names.lookup(key, host.sheet),
    };
    if let Some(def) = def {
        seen.push(key.clone());
        let f = def.formula.clone();
        collect_node(wb, &f.root, host, true, scan, out, seen);
        seen.pop();
    }
}

fn operand_rects(
    wb: crate::host::BookRef<'_>,
    node: &Node,
    host: CellAddr,
    wrap: bool,
) -> Option<Vec<(SheetId, Rect)>> {
    use xlcalc_parser::ast::BinOp;
    match node.unwrap_ws() {
        Node::Paren(x) => operand_rects(wb, x, host, wrap),
        Node::Ref(sheet, cref) => {
            let rect = resolve_rect(cref, host, wrap)?;
            let ids = sheets_of(wb, sheet, host);
            (ids.len() == 1).then(|| vec![(ids[0], rect)])
        }
        Node::Binary(BinOp::Range, a, b) => {
            let (Node::Ref(sa, ca), Node::Ref(sb, cb)) = (a.unwrap_ws(), b.unwrap_ws()) else {
                return None;
            };
            let (ra, rb) = (resolve_rect(ca, host, wrap)?, resolve_rect(cb, host, wrap)?);
            let (xa, xb) = (sheets_of(wb, sa, host), sheets_of(wb, sb, host));
            (xa.len() == 1 && xa == xb).then(|| vec![(xa[0], ra.union_bounds(&rb))])
        }
        Node::Binary(BinOp::Union, a, b) => {
            let mut v = operand_rects(wb, a, host, wrap)?;
            v.extend(operand_rects(wb, b, host, wrap)?);
            Some(v)
        }
        n @ Node::Binary(BinOp::Intersect, ..) => isect_pieces(wb, n, host, wrap),
        _ => None,
    }
}

fn isect_pieces(
    wb: crate::host::BookRef<'_>,
    node: &Node,
    host: CellAddr,
    wrap: bool,
) -> Option<Vec<(SheetId, Rect)>> {
    let Node::Binary(xlcalc_parser::ast::BinOp::Intersect, a, b) = node.unwrap_ws() else {
        return None;
    };
    let (xs, ys) = (
        operand_rects(wb, a, host, wrap)?,
        operand_rects(wb, b, host, wrap)?,
    );
    let mut out = Vec::new();
    for (sx, rx) in &xs {
        for (sy, ry) in &ys {
            if sx == sy {
                if let Some(r) = rx.intersection(ry) {
                    out.push((*sx, r));
                }
            }
        }
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn area_shift_equals_registering_the_shifted_rects() {
        let mut state = 88172645463325252u64;
        let mut next = move |n: u32| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            (state % n as u64) as u32
        };
        let sheet = SheetId(0);
        let (mut few, mut many) = (0, 0);
        for round in 0..300 {
            let count = [4, 20, 150][round % 3];
            let rows = next(2) == 0;
            let insert = next(2) == 0;
            let (at, n) = (next(50), next(4) + 1);
            let (first, delta) = if insert {
                (at, n as i64)
            } else {
                (at + n, -(n as i64))
            };

            let limit = (round % 2 == 1).then(|| {
                let a = next(8);
                (a, (a + next(4)).min(7))
            });
            let in_band = |r: &Rect| {
                limit.is_none_or(|(l0, l1)| {
                    let (a, b) = if rows { (r.c0, r.c1) } else { (r.r0, r.r1) };
                    l0 <= a && b <= l1
                })
            };
            let mut g = DepGraph::default();
            let mut regs: Vec<(FormulaId, Rect)> = Vec::new();
            for f in 0..count {
                let (a, b) = (next(60), next(60));
                let (c, d) = (next(8), next(8));
                let (lo, hi) = (a.min(b), a.max(b));

                if lo < first && hi >= at {
                    continue;
                }
                let rect = if rows {
                    Rect::new(lo, c.min(d), hi, c.max(d))
                } else {
                    Rect::new(c.min(d), lo, c.max(d), hi)
                };

                let cross = if rows {
                    (rect.c0, rect.c1)
                } else {
                    (rect.r0, rect.r1)
                };
                if limit.is_some_and(|(l0, l1)| !in_band(&rect) && cross.1 >= l0 && cross.0 <= l1) {
                    continue;
                }

                g.add(
                    f,
                    &[xlcalc_model::workbook::precs::Prec::Range(sheet, rect)],
                );
                regs.push((f, rect));
            }
            let moved = regs
                .iter()
                .filter(|(_, r)| in_band(r) && (if rows { r.r0 } else { r.c0 }) >= first)
                .count();
            if moved <= 32 {
                few += 1;
            } else {
                many += 1;
            }
            g.shift_areas(sheet, rows, first, delta, limit);
            let mut fresh = DepGraph::default();
            for (f, r) in &regs {
                let mut r = *r;
                if in_band(&r) && rows && r.r0 >= first {
                    (r.r0, r.r1) = ((r.r0 as i64 + delta) as u32, (r.r1 as i64 + delta) as u32);
                } else if in_band(&r) && !rows && r.c0 >= first {
                    (r.c0, r.c1) = ((r.c0 as i64 + delta) as u32, (r.c1 as i64 + delta) as u32);
                }
                fresh.add(*f, &[xlcalc_model::workbook::precs::Prec::Range(sheet, r)]);
            }
            let sorted = |g: &DepGraph, q: Rect| {
                let mut out = Vec::new();
                g.dependents_of_rect(sheet, &q, &mut out);
                out.sort_unstable();
                out
            };
            for _ in 0..40 {
                let (a, b, c, d) = (next(70), next(70), next(10), next(10));
                let q = Rect::new(a.min(b), c.min(d), a.max(b), c.max(d));
                assert_eq!(sorted(&g, q), sorted(&fresh, q), "round {round} {q:?}");
            }
            let key = |g: &DepGraph| {
                let mut v: Vec<_> = g
                    .read_rects(sheet)
                    .iter()
                    .map(|r| (r.r0, r.c0, r.r1, r.c1))
                    .collect();
                v.sort_unstable();
                v
            };
            assert_eq!(key(&g), key(&fresh), "round {round}");

            for (f, r) in regs.iter().take(5) {
                let mut r = *r;
                if in_band(&r) && rows && r.r0 >= first {
                    (r.r0, r.r1) = ((r.r0 as i64 + delta) as u32, (r.r1 as i64 + delta) as u32);
                } else if in_band(&r) && !rows && r.c0 >= first {
                    (r.c0, r.c1) = ((r.c0 as i64 + delta) as u32, (r.c1 as i64 + delta) as u32);
                }
                g.remove(*f, &[xlcalc_model::workbook::precs::Prec::Range(sheet, r)]);
                fresh.remove(*f, &[xlcalc_model::workbook::precs::Prec::Range(sheet, r)]);
            }
            assert_eq!(key(&g), key(&fresh), "round {round} after removals");
        }
        assert!(few > 20 && many > 20, "few {few}, many {many}");
    }

    #[test]
    fn lazy_point_shifts_equal_rewriting_the_keys() {
        use std::collections::BTreeSet;
        struct Rng(u64);
        impl Rng {
            fn next(&mut self, n: u32) -> u32 {
                self.0 ^= self.0 << 13;
                self.0 ^= self.0 >> 7;
                self.0 ^= self.0 << 17;
                (self.0 % n as u64) as u32
            }
        }
        let mut lazy_inserts = 0;
        for seed in 1..400u64 {
            let mut rng = Rng(seed * 2654435761 + 88172645463325252);
            let mut g = DepGraph::default();
            let sheet = SheetId(0);
            let mut model: BTreeMap<(u32, u32), BTreeSet<FormulaId>> = BTreeMap::new();
            for step in 0..60 {
                let (r, c, f) = (rng.next(40), rng.next(6), rng.next(20));
                match rng.next(10) {
                    0..=3 => {
                        g.add(f, &[xlcalc_model::workbook::precs::Prec::Cell(sheet, r, c)]);
                        model.entry((r, c)).or_default().insert(f);
                    }
                    4 => {
                        g.remove(f, &[xlcalc_model::workbook::precs::Prec::Cell(sheet, r, c)]);
                        if let Some(v) = model.get_mut(&(r, c)) {
                            v.remove(&f);
                            if v.is_empty() {
                                model.remove(&(r, c));
                            }
                        }
                    }
                    5 | 6 => {
                        let n = rng.next(3) + 1;
                        g.shift_points(sheet, true, r, n as i64, None);
                        lazy_inserts += 1;
                        model = model
                            .into_iter()
                            .map(|((a, b), v)| ((if a >= r { a + n } else { a }, b), v))
                            .collect();
                    }
                    7 => {
                        let n = rng.next(3) + 1;
                        let dead: Vec<_> = model
                            .keys()
                            .filter(|(a, _)| *a >= r && *a < r + n)
                            .copied()
                            .collect();
                        for k in dead {
                            for f in model.remove(&k).unwrap() {
                                g.remove(
                                    f,
                                    &[xlcalc_model::workbook::precs::Prec::Cell(sheet, k.0, k.1)],
                                );
                            }
                        }
                        g.shift_points(sheet, true, r + n, -(n as i64), None);
                        model = model
                            .into_iter()
                            .map(|((a, b), v)| ((if a >= r + n { a - n } else { a }, b), v))
                            .collect();
                    }
                    9 if seed % 2 == 0 => {
                        let n = rng.next(3) + 1;
                        let (l0, l1) = (c.min(c + rng.next(3)), c + rng.next(3));
                        let (l0, l1) = (l0.min(l1), l0.max(l1));
                        let rows = rng.next(2) == 0;
                        let band = if rows { (l0, l1) } else { (l0 * 4, l1 * 4 + 3) };
                        g.shift_points(sheet, rows, if rows { r } else { c }, n as i64, Some(band));
                        model = model
                            .into_iter()
                            .map(|((a, b), v)| {
                                let k = if rows {
                                    (
                                        if a >= r && band.0 <= b && b <= band.1 {
                                            a + n
                                        } else {
                                            a
                                        },
                                        b,
                                    )
                                } else {
                                    (
                                        a,
                                        if b >= c && band.0 <= a && a <= band.1 {
                                            b + n
                                        } else {
                                            b
                                        },
                                    )
                                };
                                (k, v)
                            })
                            .collect();
                    }
                    8 => {
                        let n = rng.next(2) + 1;
                        g.shift_points(sheet, false, c, n as i64, None);
                        model = model
                            .into_iter()
                            .map(|((a, b), v)| ((a, if b >= c { b + n } else { b }), v))
                            .collect();
                    }
                    _ => {}
                }

                for r in 0..50 {
                    for c in 0..9 {
                        let mut got = Vec::new();
                        g.dependents_of_cell_raw(sheet, r, c, &mut got);
                        got.sort_unstable();
                        let want: Vec<_> = model
                            .get(&(r, c))
                            .map(|v| v.iter().copied().collect())
                            .unwrap_or_default();
                        assert_eq!(got, want, "seed {seed} step {step} cell {r},{c}");
                    }
                }
                for _ in 0..4 {
                    let (a, b) = (rng.next(50), rng.next(50));
                    let (c0, c1) = (rng.next(8), rng.next(8));
                    let rect = Rect::new(a.min(b), c0.min(c1), a.max(b), c0.max(c1));
                    let mut got = Vec::new();
                    g.dependents_of_rect_raw(sheet, &rect, &mut got);
                    got.sort_unstable();
                    let mut want = Vec::new();
                    for (&(r, c), v) in &model {
                        if r >= rect.r0 && r <= rect.r1 && c >= rect.c0 && c <= rect.c1 {
                            want.extend(v.iter().copied());
                        }
                    }
                    want.sort_unstable();
                    assert_eq!(got, want, "seed {seed} step {step} rect {rect:?}");
                }
                let mut cells: Vec<_> = g.read_rects(sheet).iter().map(|r| (r.r0, r.c0)).collect();
                cells.sort_unstable();
                assert_eq!(cells, model.keys().copied().collect::<Vec<_>>());
            }
        }
        assert!(lazy_inserts > 1000);
    }

    type OldCellReaders = BTreeMap<(u32, u32), SmallVec<[FormulaId; 2]>>;
    type OldEntry = GeomWithData<Rectangle<[i64; 2]>, FormulaId>;

    #[derive(Default)]
    struct OldGraph {
        points: FxHashMap<SheetId, OldCellReaders>,
        lines: FxHashMap<SheetId, LineTags>,
        ranges: FxHashMap<SheetId, RTree<OldEntry>>,
        names: FxHashMap<Text, FxHashSet<FormulaId>>,
    }

    impl OldGraph {
        fn add(&mut self, fid: FormulaId, precs: &[Prec]) {
            for p in precs {
                match p {
                    xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => {
                        let v = self
                            .points
                            .entry(*s)
                            .or_default()
                            .entry((*r, *c))
                            .or_default();
                        if !v.contains(&fid) {
                            v.push(fid);
                        }
                    }
                    xlcalc_model::workbook::precs::Prec::Range(s, rect) => match shape_of(rect) {
                        Shape::Cols(a, b) => self.lines.entry(*s).or_default().cols.add(a, b, fid),
                        Shape::Rows(a, b) => self.lines.entry(*s).or_default().rows.add(a, b, fid),
                        Shape::Area => {
                            self.ranges
                                .entry(*s)
                                .or_default()
                                .insert(GeomWithData::new(rect_geom(rect), fid));
                        }
                    },
                    xlcalc_model::workbook::precs::Prec::Name(k) => {
                        self.names.entry(k.clone()).or_default().insert(fid);
                    }
                }
            }
        }

        fn remove(&mut self, fid: FormulaId, precs: &[Prec]) {
            for p in precs {
                match p {
                    xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => {
                        if let Some(m) = self.points.get_mut(s) {
                            if let Some(v) = m.get_mut(&(*r, *c)) {
                                v.retain(|f| *f != fid);
                                if v.is_empty() {
                                    m.remove(&(*r, *c));
                                }
                            }
                        }
                    }
                    xlcalc_model::workbook::precs::Prec::Range(s, rect) => match shape_of(rect) {
                        Shape::Cols(a, b) => {
                            if let Some(t) = self.lines.get_mut(s) {
                                t.cols.remove(a, b, fid);
                            }
                        }
                        Shape::Rows(a, b) => {
                            if let Some(t) = self.lines.get_mut(s) {
                                t.rows.remove(a, b, fid);
                            }
                        }
                        Shape::Area => {
                            if let Some(t) = self.ranges.get_mut(s) {
                                t.remove(&GeomWithData::new(rect_geom(rect), fid));
                            }
                        }
                    },
                    xlcalc_model::workbook::precs::Prec::Name(k) => {
                        if let Some(set) = self.names.get_mut(k) {
                            set.remove(&fid);
                        }
                    }
                }
            }
        }

        fn rect(&self, sheet: SheetId, rect: &Rect, out: &mut Vec<FormulaId>) {
            if let Some(m) = self.points.get(&sheet) {
                for (&(_, c), v) in m.range((rect.r0, 0)..=(rect.r1, u32::MAX)) {
                    if c >= rect.c0 && c <= rect.c1 {
                        out.extend_from_slice(v);
                    }
                }
            }
            if let Some(t) = self.ranges.get(&sheet) {
                let env = AABB::from_corners(
                    [rect.r0 as i64, rect.c0 as i64],
                    [rect.r1 as i64, rect.c1 as i64],
                );
                out.extend(t.locate_in_envelope_intersecting(&env).map(|e| e.data));
            }
            if let Some(t) = self.lines.get(&sheet) {
                t.cols.query(rect.c0, rect.c1, out);
                t.rows.query(rect.r0, rect.r1, out);
            }
        }
    }

    struct Rng(u64);
    impl Rng {
        fn next(&mut self, n: u32) -> u32 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            ((self.0 >> 11) % u64::from(n)) as u32
        }
    }

    fn rand_prec(g: &mut Rng) -> Prec {
        let s = SheetId(g.next(2));
        match g.next(10) {
            0..=1 => xlcalc_model::workbook::precs::Prec::Cell(s, g.next(8), g.next(5)),
            2 => xlcalc_model::workbook::precs::Prec::Name(Text::from(
                ["A", "B", "C"][g.next(3) as usize],
            )),
            3 => {
                let (a, b) = (g.next(5), g.next(5));
                xlcalc_model::workbook::precs::Prec::Range(
                    s,
                    Rect::new(0, a.min(b), MAX_ROWS - 1, a.max(b)),
                )
            }
            4 => {
                let (a, b) = (g.next(8), g.next(8));
                xlcalc_model::workbook::precs::Prec::Range(
                    s,
                    Rect::new(a.min(b), 0, a.max(b), MAX_COLS - 1),
                )
            }

            5..=7 => {
                let k = g.next(4);
                xlcalc_model::workbook::precs::Prec::Range(s, Rect::new(k, 0, k + 3, 2))
            }
            _ => {
                let (a, b, c, d) = (g.next(8), g.next(8), g.next(5), g.next(5));
                xlcalc_model::workbook::precs::Prec::Range(
                    s,
                    Rect::new(a.min(b), c.min(d), a.max(b), c.max(d)),
                )
            }
        }
    }

    fn sorted(mut v: Vec<FormulaId>) -> Vec<FormulaId> {
        v.sort_unstable();
        v.dedup();
        v
    }

    #[test]
    fn shared_range_entries_match_old_graph() {
        for seed in 1..=200u64 {
            let mut g = Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1);
            let (mut new, mut old) = (DepGraph::default(), OldGraph::default());
            let mut live: Vec<(FormulaId, Vec<Prec>)> = Vec::new();
            for step in 0..400u32 {
                if live.is_empty() || g.next(10) < 6 {
                    let fid = 1 + step;
                    let precs: Vec<Prec> = (0..1 + g.next(3)).map(|_| rand_prec(&mut g)).collect();
                    new.add(fid, &precs);
                    old.add(fid, &precs);
                    live.push((fid, precs));
                } else {
                    let i = g.next(live.len() as u32) as usize;
                    let (fid, precs) = live.swap_remove(i);
                    new.remove(fid, &precs);
                    old.remove(fid, &precs);
                }
                let s = SheetId(g.next(2));
                let (a, b, c, d) = (g.next(10), g.next(10), g.next(6), g.next(6));
                let rect = Rect::new(a.min(b), c.min(d), a.max(b), c.max(d));
                let (mut x, mut y) = (Vec::new(), Vec::new());
                new.dependents_of_rect(s, &rect, &mut x);
                old.rect(s, &rect, &mut y);
                assert_eq!(sorted(x), sorted(y), "seed {seed} step {step} rect");
                let (mut x, mut y) = (Vec::new(), Vec::new());
                new.dependents_of_cell(s, rect.r0, rect.c0, &mut x);
                old.rect(s, &Rect::new(rect.r0, rect.c0, rect.r0, rect.c0), &mut y);
                assert_eq!(sorted(x), sorted(y), "seed {seed} step {step} cell");
                for k in ["A", "B", "C"] {
                    let (mut x, mut y) = (Vec::new(), Vec::new());
                    new.dependents_of_name(k, &mut x);
                    if let Some(set) = old.names.get(k) {
                        y.extend(set.iter().copied());
                    }
                    assert_eq!(sorted(x), sorted(y), "seed {seed} step {step} name {k}");
                }
            }
            for idx in new.ranges.values() {
                for (_, g) in idx.slots.iter().flatten() {
                    if let RectReaders::Many(g) = g {
                        assert!(g
                            .by_seq
                            .keys()
                            .zip(g.by_seq.keys().skip(1))
                            .all(|(a, b)| a < b));
                        assert_eq!(g.by_seq.len(), g.seq_of.len());
                    }
                }
                assert_eq!(idx.by_rect.len(), idx.tree.size());
            }
        }
    }

    #[test]
    fn batched_removals_match_old_graph() {
        for seed in 1..=12u64 {
            let mut g = Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1);
            let (mut new, mut old) = (DepGraph::default(), OldGraph::default());
            let mut live: Vec<(FormulaId, Vec<Prec>)> = Vec::new();
            let s = SheetId(0);
            let n = if seed % 2 == 0 { 40 } else { 900 };
            let mut next_fid = 1;
            let mut add =
                |new: &mut DepGraph, old: &mut OldGraph, g: &mut Rng, live: &mut Vec<_>| {
                    let (r, c) = (g.next(400), g.next(40));
                    let mut precs = vec![Prec::Range(s, Rect::new(r, c, r + g.next(3), c + 1))];
                    if g.next(3) == 0 {
                        precs.push(Prec::Cell(s, r, c));
                    }
                    new.add(next_fid, &precs);
                    old.add(next_fid, &precs);
                    live.push((next_fid, precs));
                    next_fid += 1;
                };
            for _ in 0..n {
                add(&mut new, &mut old, &mut g, &mut live);
            }
            new.begin_removals();
            for step in 0..n {
                if g.next(5) == 0 {
                    add(&mut new, &mut old, &mut g, &mut live);
                } else if !live.is_empty() {
                    let i = g.next(live.len() as u32) as usize;
                    let (fid, precs) = live.swap_remove(i);
                    new.remove(fid, &precs);
                    old.remove(fid, &precs);
                }
                let (r, c) = (g.next(400), g.next(40));
                let rect = Rect::new(r, c, r + g.next(20), c + g.next(4));
                let (mut x, mut y) = (Vec::new(), Vec::new());
                new.dependents_of_rect(s, &rect, &mut x);
                old.rect(s, &rect, &mut y);
                assert_eq!(sorted(x), sorted(y), "seed {seed} step {step}");
            }
            new.end_removals();
            for idx in new.ranges.values() {
                assert!(idx.stale.is_empty());
                assert_eq!(idx.by_rect.len(), idx.tree.size(), "seed {seed}");
                assert_eq!(
                    idx.slots.iter().filter(|s| s.is_none()).count(),
                    idx.free.len(),
                    "seed {seed}"
                );
            }
            for r in (0..400).step_by(7) {
                let rect = Rect::new(r, 0, r + 9, 45);
                let (mut x, mut y) = (Vec::new(), Vec::new());
                new.dependents_of_rect(s, &rect, &mut x);
                old.rect(s, &rect, &mut y);
                assert_eq!(sorted(x), sorted(y), "seed {seed} after");
            }
        }
    }

    #[test]
    fn point_readers_match_old_vectors_in_order() {
        for seed in 1..=100u64 {
            let mut g = Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1);
            let (mut new, mut old) = (DepGraph::default(), OldGraph::default());
            let mut live: Vec<(FormulaId, Vec<Prec>)> = Vec::new();
            for step in 0..600u32 {
                if live.is_empty() || g.next(10) < 6 {
                    let fid = 1 + g.next(1000);

                    let precs: Vec<Prec> = (0..1 + g.next(3))
                        .map(|_| {
                            xlcalc_model::workbook::precs::Prec::Cell(
                                SheetId(g.next(2)),
                                g.next(3),
                                g.next(2),
                            )
                        })
                        .collect();
                    new.add(fid, &precs);
                    old.add(fid, &precs);
                    live.push((fid, precs));
                } else {
                    let i = g.next(live.len() as u32) as usize;
                    let (fid, precs) = live.swap_remove(i);
                    new.remove(fid, &precs);
                    old.remove(fid, &precs);
                }
                let s = SheetId(g.next(2));
                let (r, c) = (g.next(3), g.next(2));
                let (mut x, mut y) = (Vec::new(), Vec::new());
                new.dependents_of_cell_raw(s, r, c, &mut x);
                old.rect(s, &Rect::new(r, c, r, c), &mut y);
                assert_eq!(x, y, "seed {seed} step {step} cell");
                let rect = Rect::new(0, 0, g.next(3), g.next(2));
                let (mut x, mut y) = (Vec::new(), Vec::new());
                new.dependents_of_rect_raw(s, &rect, &mut x);
                old.rect(s, &rect, &mut y);
                assert_eq!(x, y, "seed {seed} step {step} rect");
            }
        }
    }

    #[test]
    fn add_many_matches_add_in_turn() {
        for seed in 1..=100u64 {
            let mut g = Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1);
            let (mut one, mut many) = (DepGraph::default(), DepGraph::default());

            for fid in 0..g.next(4) {
                let p = [xlcalc_model::workbook::precs::Prec::Cell(
                    SheetId(1),
                    g.next(5),
                    0,
                )];
                one.add(fid, &p);
                many.add(fid, &p);
            }
            let items: Vec<(FormulaId, Vec<Prec>)> = (0..300u32)
                .map(|i| {
                    let precs = (0..1 + g.next(3))
                        .map(|_| match g.next(4) {
                            0 => rand_prec(&mut g),
                            _ => xlcalc_model::workbook::precs::Prec::Cell(
                                SheetId(g.next(2)),
                                g.next(6),
                                g.next(3),
                            ),
                        })
                        .collect();
                    (10 + i / (1 + g.next(3)), precs)
                })
                .collect();
            for (fid, p) in &items {
                one.add(*fid, p);
            }
            many.add_many(items.iter().map(|(f, p)| (*f, &p[..])));
            assert_eq!(one.epoch(), many.epoch(), "seed {seed}");
            assert_eq!(one.contents(), many.contents(), "seed {seed}");
            for s in 0..2 {
                let s = SheetId(s);
                for r in 0..7 {
                    for c in 0..4 {
                        let (mut x, mut y) = (Vec::new(), Vec::new());
                        one.dependents_of_cell_raw(s, r, c, &mut x);
                        many.dependents_of_cell_raw(s, r, c, &mut y);
                        assert_eq!(x, y, "seed {seed} cell {r} {c}");
                    }
                }
                let rect = Rect::new(1, 0, 4, 2);
                let (mut x, mut y) = (Vec::new(), Vec::new());
                one.dependents_of_rect_raw(s, &rect, &mut x);
                many.dependents_of_rect_raw(s, &rect, &mut y);
                assert_eq!(x, y, "seed {seed} rect");
            }
        }
    }
}
