use crate::workbook::{EditError, Model};
use rstar::primitives::{GeomWithData, Rectangle};
use rstar::{RTree, AABB};
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_formula::edit_geom::{inside, offset, Axis, Shift};

pub const MERGED_CELL: &str = "We can't do that to a merged cell.";
pub fn merged_cell() -> EditError {
    EditError::Compile(MERGED_CELL.into())
}

#[derive(Default, Clone, Debug)]
pub struct Merges {
    pub areas: Vec<(SheetId, Rect)>,

    pub index: std::sync::OnceLock<rustc_hash::FxHashMap<SheetId, RTree<MergeEntry>>>,
}
pub type MergeEntry = GeomWithData<Rectangle<[i64; 2]>, usize>;
pub fn merge_entry(r: &Rect, at: usize) -> MergeEntry {
    GeomWithData::new(
        Rectangle::from_corners([r.r0 as i64, r.c0 as i64], [r.r1 as i64, r.c1 as i64]),
        at,
    )
}
impl Merges {
    pub fn tree(&self, sheet: SheetId) -> Option<&RTree<MergeEntry>> {
        self.index
            .get_or_init(|| {
                let mut by: rustc_hash::FxHashMap<SheetId, Vec<MergeEntry>> = Default::default();
                for (i, (s, r)) in self.areas.iter().enumerate() {
                    by.entry(*s).or_default().push(merge_entry(r, i));
                }
                by.into_iter()
                    .map(|(s, v)| (s, RTree::bulk_load(v)))
                    .collect()
            })
            .get(&sheet)
    }

    pub fn push(&mut self, a: (SheetId, Rect)) {
        self.areas.push(a);
        let at = self.areas.len() - 1;
        if let Some(m) = self.index.get_mut() {
            m.entry(a.0).or_default().insert(merge_entry(&a.1, at));
        }
    }

    pub fn extend(&mut self, add: impl IntoIterator<Item = (SheetId, Rect)>) {
        for a in add {
            self.push(a);
        }
    }

    pub fn set(&mut self, areas: Vec<(SheetId, Rect)>) {
        self.areas = areas;
        self.index = Default::default();
    }

    pub fn retain(&mut self, f: impl FnMut(&(SheetId, Rect)) -> bool) {
        let n = self.areas.len();
        self.areas.retain(f);
        if self.areas.len() != n {
            self.index = Default::default();
        }
    }

    pub fn hitting(&self, sheet: SheetId, rect: &Rect) -> Vec<Rect> {
        let Some(t) = self.tree(sheet) else {
            return Vec::new();
        };
        let env = AABB::from_corners(
            [rect.r0 as i64, rect.c0 as i64],
            [rect.r1 as i64, rect.c1 as i64],
        );
        let mut hit: Vec<usize> = t
            .locate_in_envelope_intersecting(&env)
            .map(|e| e.data)
            .collect();
        hit.sort_unstable();
        hit.into_iter().map(|i| self.areas[i].1).collect()
    }

    pub fn drop_hitting(&mut self, sheet: SheetId, rect: &Rect) {
        if !self.hitting(sheet, rect).is_empty() {
            self.retain(|(s, m)| !(*s == sheet && m.intersects(rect)));
        }
    }
}
impl crate::workbook::Model {
    pub fn merges(&self, sheet: SheetId) -> Vec<Rect> {
        self.merges
            .areas
            .iter()
            .filter(|(s, _)| *s == sheet)
            .map(|(_, r)| *r)
            .collect()
    }

    pub fn merge_at(&self, addr: CellAddr) -> Option<Rect> {
        if self.merges.areas.is_empty() {
            return None;
        }
        let cell = AABB::from_point([addr.row as i64, addr.col as i64]);
        self.merges
            .tree(addr.sheet)?
            .locate_in_envelope_intersecting(&cell)
            .map(|e| e.data)
            .min()
            .map(|i| self.merges.areas[i].1)
    }
}
impl crate::workbook::Model {
    pub fn merged_hidden(&self, addr: CellAddr) -> bool {
        !self.merges.areas.is_empty()
            && self
                .merge_at(addr)
                .is_some_and(|r| (r.r0, r.c0) != (addr.row, addr.col))
    }
}
impl crate::workbook::Model {
    pub fn merge_intersects(&self, sheet: SheetId, rect: &Rect) -> bool {
        self.merges.tree(sheet).is_some_and(|t| {
            t.locate_in_envelope_intersecting(&AABB::from_corners(
                [rect.r0 as i64, rect.c0 as i64],
                [rect.r1 as i64, rect.c1 as i64],
            ))
            .next()
            .is_some()
        })
    }
}
impl crate::workbook::Model {
    pub fn copy_merges(&mut self, from: SheetId, to: SheetId) {
        let add: Vec<_> = self
            .merges
            .areas
            .iter()
            .filter(|(s, _)| *s == from)
            .map(|(_, m)| (to, *m))
            .collect();
        self.merges.extend(add);
    }
}
impl crate::workbook::Model {
    pub fn import_merges(&mut self, other: &Model, from: SheetId, to: SheetId) {
        let add: Vec<_> = other.merges(from).into_iter().map(|m| (to, m)).collect();
        self.merges.extend(add);
    }
}
impl crate::workbook::Model {
    pub fn unmerge_for_table(&mut self, sheet: SheetId, rect: Rect) {
        self.merges.drop_hitting(sheet, &rect);
    }
}
impl crate::workbook::Model {
    pub fn guard_merges_rect(&self, sheet: SheetId, rect: Rect) -> Result<(), EditError> {
        if self
            .merges(sheet)
            .iter()
            .any(|m| m.intersects(&rect) && !inside(m, &rect))
        {
            return Err(merged_cell());
        }
        Ok(())
    }
}
impl crate::workbook::Model {
    pub fn guard_merges_touch(&self, sheet: SheetId, rect: Rect) -> Result<(), EditError> {
        if self.merge_intersects(sheet, &rect) {
            return Err(EditError::Compile(
                "To do this, all the merged cells need to be the same size.".into(),
            ));
        }
        Ok(())
    }
}
impl crate::workbook::Model {
    pub fn guard_merge_array(&self, sheet: SheetId, rect: Rect) -> Result<(), EditError> {
        if !rect.is_cell() && self.merge_intersects(sheet, &rect) {
            return Err(merged_cell());
        }
        Ok(())
    }
}
impl crate::workbook::Model {
    pub fn guard_merges_sort(&self, sheet: SheetId, rect: Rect) -> Result<(), EditError> {
        let ms: Vec<Rect> = self
            .merges
            .hitting(sheet, &rect)
            .into_iter()
            .filter(|m| rect.rows() > 1 || inside(m, &rect))
            .collect();
        if ms.is_empty() {
            return Ok(());
        }
        let same = ms
            .iter()
            .all(|m| inside(m, &rect) && m.rows() == ms[0].rows() && m.cols() == ms[0].cols());
        let covered: u64 = ms.iter().map(|m| m.cell_count()).sum();
        if !same || covered != rect.cell_count() {
            return Err(EditError::Compile(
                "To do this, all the merged cells need to be the same size.".into(),
            ));
        }
        Ok(())
    }
}
impl crate::workbook::Model {
    pub fn has_merges(&self) -> bool {
        !self.merges.areas.is_empty()
    }

    pub fn shift_merges(&mut self, s: &Shift) -> bool {
        if self.merges.areas.is_empty() {
            return false;
        }
        let mut out = Vec::new();
        for &(sheet, m) in &self.merges.areas {
            if sheet != s.sheet {
                out.push((sheet, m));
                continue;
            }
            let (p, q, u, v) = match s.axis {
                Axis::Rows => (m.r0, m.r1, m.c0, m.c1),
                Axis::Cols => (m.c0, m.c1, m.r0, m.r1),
            };
            let (l0, l1) = s.limit.unwrap_or((0, u32::MAX));
            if v < l0 || u > l1 || q < s.at {
                out.push((sheet, m));
                continue;
            }
            if !(l0 <= u && v <= l1) {
                continue;
            }
            let span = if s.insert {
                let n = |i: u32| if i >= s.at { i + s.count } else { i };

                Some((if p >= s.at { n(p) } else { p }, n(q)))
            } else {
                let end = s.at + s.count - 1;
                let keep: Vec<u32> = (p..=q).filter(|&i| i < s.at || i > end).collect();
                keep.first().map(|&a| {
                    let f = |i: u32| if i > end { i - s.count } else { i };
                    (f(a), f(*keep.last().unwrap()))
                })
            };
            let Some((np, nq)) = span else { continue };
            let max = match s.axis {
                Axis::Rows => xlcalc_core::address::MAX_ROWS,
                Axis::Cols => xlcalc_core::address::MAX_COLS,
            };
            if nq >= max {
                continue;
            }
            let r = match s.axis {
                Axis::Rows => Rect::new(np, m.c0, nq, m.c1),
                Axis::Cols => Rect::new(m.r0, np, m.r1, nq),
            };
            if !r.is_cell() {
                out.push((sheet, r));
            }
        }
        let dissolved = out.len() < self.merges.areas.len();
        self.merges.set(out);
        dissolved
    }

    pub fn merge_cut_sideways(&self, s: &Shift) -> bool {
        let Some((l0, l1)) = s.limit else {
            return false;
        };
        self.merges.areas.iter().any(|&(sheet, m)| {
            let (q, u, v) = match s.axis {
                Axis::Rows => (m.r1, m.c0, m.c1),
                Axis::Cols => (m.c1, m.r0, m.r1),
            };
            sheet == s.sheet && !(v < l0 || u > l1 || q < s.at) && !(l0 <= u && v <= l1)
        })
    }

    pub fn unmerge_cut_sideways(&mut self, s: &Shift) {
        let Some((l0, l1)) = s.limit else { return };
        self.merges.retain(|&(sheet, m)| {
            let (q, u, v) = match s.axis {
                Axis::Rows => (m.r1, m.c0, m.c1),
                Axis::Cols => (m.c1, m.r0, m.r1),
            };
            sheet != s.sheet || v < l0 || u > l1 || q < s.at || (l0 <= u && v <= l1)
        });
    }
}
impl crate::workbook::Model {
    pub fn move_merges(
        &mut self,
        ss: SheetId,
        src: Rect,
        ds: SheetId,
        dest: Rect,
    ) -> Result<(), EditError> {
        if self.merges.areas.is_empty() {
            return Ok(());
        }
        self.guard_merges_rect(ss, src)?;
        let (dr, dc) = (
            dest.r0 as i64 - src.r0 as i64,
            dest.c0 as i64 - src.c0 as i64,
        );
        let mut out = Vec::new();
        let mut moved = Vec::new();
        for &(sheet, m) in &self.merges.areas {
            if sheet == ss && inside(&m, &src) {
                moved.push((ds, offset(&m, dr, dc)));
            } else if sheet == ds && m.intersects(&dest) {
            } else {
                out.push((sheet, m));
            }
        }
        out.extend(moved);
        self.merges.set(out);
        Ok(())
    }
}
impl crate::workbook::Model {
    pub fn suspend_merges(&mut self, sheet: SheetId, ms: &[Rect], off: bool) {
        if off {
            self.merges
                .retain(|(s, x)| !(*s == sheet && ms.contains(x)));
        } else {
            self.merges.extend(ms.iter().map(|m| (sheet, *m)));
        }
    }
}
