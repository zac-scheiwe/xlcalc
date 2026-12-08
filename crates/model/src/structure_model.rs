use std::sync::Arc;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_ROWS};

use crate::datatable::{DataTable, PART_ERROR};
use crate::workbook::{EditError, FormulaId};
use xlcalc_formula::edit_geom::{
    map_refs, normalize_cref, resolve, shift_cref, targets_sheet, within_limit, Axis, RefEdit,
    Shift,
};
use xlcalc_formula::formula::{CRef, Formula, SheetRef};
use xlcalc_formula::formula_print::cref_text;
impl crate::workbook::Model {
    pub fn copy_ref_edit(
        &self,
        sh: &SheetRef,
        cref: &CRef,
        from: CellAddr,
        to: CellAddr,
    ) -> RefEdit {
        let dead = match sh {
            SheetRef::Sheet(id) => self.sheet(*id).is_none(),
            SheetRef::Span(a, b) => self.sheet(*a).is_none() || self.sheet(*b).is_none(),
            _ => false,
        };
        if dead {
            return match xlcalc_formula::edit_geom::rebase(cref, from, to) {
                Some(c) => RefEdit::Set(sh.clone(), c),
                None => RefEdit::Keep,
            };
        }
        match cref_text(cref, to) {
            Some(_) => RefEdit::Set(sh.clone(), normalize_cref(cref, to)),
            None => RefEdit::Dead(sh.clone()),
        }
    }
}
impl crate::workbook::Model {
    pub fn calc_sources_shifted(
        &self,
        ti: usize,
        sources: Vec<(u32, FormulaId, Arc<Formula>)>,
        s: &Shift,
    ) -> Vec<(u32, FormulaId, Arc<Formula>)> {
        let t = &self.tables[ti];
        let d0 = t.data_start();
        sources
            .into_iter()
            .map(|(col, fid, f)| {
                let host = CellAddr::new(t.sheet, d0, col);
                let to = if s.axis == Axis::Rows && s.insert && d0 >= s.at {
                    CellAddr::new(t.sheet, d0 + s.count, col)
                } else {
                    host
                };

                let old_d1 = t.data_rows().1.saturating_sub(s.count);
                let root = map_refs(&f.root, &mut |sheet, cref| {
                    if s.axis == Axis::Rows
                        && s.insert
                        && s.at == d0
                        && targets_sheet(sheet, host.sheet, s.sheet)
                    {
                        if let CRef::Area { r0, r1, .. } = cref {
                            let (a, b) = (
                                resolve(*r0, host.row, MAX_ROWS),
                                resolve(*r1, host.row, MAX_ROWS),
                            );
                            if a == Some(d0) && b.is_some_and(|b| b <= old_d1) {
                                return None;
                            }
                        }
                    }
                    if !targets_sheet(sheet, host.sheet, s.sheet) {
                        (host != to)
                            .then(|| shift_cref(cref, host, to, &Shift { count: 0, ..*s }).ok())
                    } else if within_limit(cref, host, s) {
                        Some(shift_cref(cref, host, to, s).ok())
                    } else {
                        s.straddle(cref, host, to).map(Some)
                    }
                });
                let nf = Arc::new(Formula {
                    root,
                    volatile: f.volatile,
                    dynamic: f.dynamic.clone(),
                    summary: Default::default(),
                });
                (col, fid, nf)
            })
            .collect()
    }
}
impl crate::workbook::Model {
    pub fn autofilter_refuses_insert(
        &self,
        sheet: SheetId,
        r: Rect,
        down: bool,
    ) -> Option<&'static str> {
        const FAILED: &str = "Insert method of Range class failed";
        const CHANGE: &str = "This will change a filtered range on your worksheet. To complete this task, please remove AutoFilters.";
        let f = self
            .views
            .get(&sheet)?
            .filters
            .iter()
            .find(|f| f.table.is_none())?
            .rect;
        if !r.intersects(&f) || (r.c0 <= f.c0 && r.c1 >= f.c1) {
            return None;
        }
        let header = r.r0 <= f.r0;
        if down {
            return header.then_some(FAILED);
        }
        let full_h = r.r1 >= f.r1;
        if r.c0 == f.c0 {
            (!(header && full_h)).then_some(CHANGE)
        } else {
            header.then_some(FAILED)
        }
    }
}
impl crate::workbook::Model {
    pub fn apostrophe_shift(&mut self, s: &Shift) {
        if !self.apostrophe.keys().any(|k| k.sheet == s.sheet) {
            return;
        }
        let old = std::mem::take(&mut self.apostrophe);
        for (k, t) in old {
            if k.sheet != s.sheet || !s.in_band(k.row, k.col) {
                self.apostrophe.insert(k, t);
                continue;
            }
            let moved = match s.axis {
                Axis::Rows => s.map_index(k.row).map(|r| CellAddr::new(k.sheet, r, k.col)),
                Axis::Cols => s.map_index(k.col).map(|c| CellAddr::new(k.sheet, k.row, c)),
            };
            if let Some(a) = moved {
                self.apostrophe.insert(a, t);
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn plan_data_table_shift(&self, s: &Shift) -> Result<Vec<DataTable>, EditError> {
        let mut out = Vec::new();
        for t in &self.data_tables {
            if t.sheet != s.sheet {
                out.push(t.clone());
                continue;
            }
            let map = |r: u32, c: u32| -> Option<(u32, u32)> {
                if !s.in_band(r, c) {
                    return Some((r, c));
                }
                match s.axis {
                    Axis::Rows => s.map_index(r).map(|n| (n, c)),
                    Axis::Cols => s.map_index(c).map(|n| (r, n)),
                }
            };
            let int = t.interior();
            let (mut gone, mut edge_gone, mut mixed) = (0u64, false, false);
            let mut delta: Option<(i64, i64)> = None;
            for r in t.rect.r0..=t.rect.r1 {
                for c in t.rect.c0..=t.rect.c1 {
                    match map(r, c) {
                        None if int.contains(r, c) => gone += 1,
                        None => edge_gone = true,
                        Some((nr, nc)) => {
                            let d = (nr as i64 - r as i64, nc as i64 - c as i64);
                            mixed |= *delta.get_or_insert(d) != d;
                        }
                    }
                }
            }
            if gone == int.cell_count() {
                continue;
            }
            if gone > 0 || edge_gone || mixed {
                return Err(EditError::Compile(PART_ERROR.into()));
            }
            let (dr, dc) = delta.unwrap_or((0, 0));
            let mut nt = t.clone();
            nt.rect = Rect::new(
                (t.rect.r0 as i64 + dr) as u32,
                (t.rect.c0 as i64 + dc) as u32,
                (t.rect.r1 as i64 + dr) as u32,
                (t.rect.c1 as i64 + dc) as u32,
            );
            nt.dirty = true;
            out.push(nt);
        }
        Ok(out)
    }
}
