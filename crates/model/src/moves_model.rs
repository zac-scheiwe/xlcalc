use xlcalc_core::address::{Rect, SheetId, MAX_COLS, MAX_ROWS};

use crate::workbook::FormulaId;
use xlcalc_formula::edit_geom::{cref_rect, edit_refs, RefEdit};
use xlcalc_formula::formula::{CRef, Rc, SheetRef};
impl crate::workbook::Model {
    pub fn paste_growth(
        &self,
        sheet: SheetId,
        d: Rect,
        cut_from: Option<(SheetId, Rect)>,
        orig: Option<&[Rect]>,
        copied_from: Option<(SheetId, Rect)>,
        active: bool,
    ) -> Option<(usize, Rect, bool, bool)> {
        self.tables.iter().enumerate().find_map(|(i, t)| {
            if t.sheet != sheet {
                return None;
            }
            let r = t.rect;

            let r_old = orig.and_then(|o| o.get(i)).copied().unwrap_or(r);
            let mut rect = r;
            let rows = !t.totals
                && r.c0 <= d.c0
                && d.c1 <= r.c1
                && d.r0 > r.r0
                && d.r0 <= r.r1 + 1
                && d.r1 > r.r1;

            let cols =
                r.r0 <= d.r0 && d.r1 <= r.r1 && d.c0 >= r.c0 && d.c0 <= r.c1 + 1 && d.c1 > r.c1;
            if rows {
                rect.r1 = d.r1;
            } else if cols {
                rect.c1 = d.c1;
            } else {
                return None;
            }
            let clash = self
                .tables
                .iter()
                .enumerate()
                .any(|(j, o)| j != i && o.sheet == sheet && o.rect.intersects(&rect));
            if clash {
                return None;
            }

            let added = if rows {
                Rect::new(r.r1 + 1, r.c0, rect.r1, r.c1)
            } else {
                Rect::new(r.r0, r.c1 + 1, r.r1, rect.c1)
            };
            let sh = self.sheet(sheet)?;

            let past = if rows {
                Rect::new(r_old.r1 + 1, d.c0, d.r1, d.c1)
            } else {
                Rect::new(d.r0, r_old.c1 + 1, d.r1, d.c1)
            };
            let edge_nonblank = sh.cells.iter_rect(past).next().is_some();

            let from_table = cut_from.is_some_and(|(s, c)| s == sheet && c.intersects(&r));

            let inside = if rows { d.r0 <= r.r1 } else { d.c0 <= r.c1 };

            let outside_src = !copied_from.is_some_and(|(s, c)| s == sheet && c.intersects(&r));
            if !from_table && !(inside && rows && outside_src && active) {
                sh.cells.iter_rect(past).next()?;
            }

            let busy = !(from_table && inside)
                && sh.cells.iter_rect(added).any(|(y, x, _)| !d.contains(y, x));
            (!busy).then_some((i, rect, rows, edge_nonblank))
        })
    }
}
impl crate::workbook::Model {
    pub fn notify_list_select(&mut self, sheet: SheetId, row: u32, col: u32) {
        for t in self.tables.iter_mut().filter(|t| t.sheet == sheet) {
            t.list_sel = t.rect.contains(row, col);
        }
    }
}
impl crate::workbook::Model {
    pub fn notify_list_area(&mut self, sheet: SheetId, area: Rect) {
        for t in self.tables.iter_mut().filter(|t| t.sheet == sheet) {
            t.list_sel = t.rect.intersects(&area);
        }
    }
}
impl crate::workbook::Model {
    pub fn first_busy_row(&self, sheet: SheetId, area: Rect) -> Option<u32> {
        let mut first = self
            .sheet(sheet)
            .and_then(|sh| sh.cells.iter_rect(area).map(|(y, _, _)| y).min());
        let ids: Vec<FormulaId> = self.formula_ids().collect();
        for fid in ids {
            let f = self.formula(fid);
            let host = f.addr;
            edit_refs(&f.formula.root, &mut |s, cref| {
                let t = match s {
                    SheetRef::Current | SheetRef::Own => host.sheet,
                    SheetRef::Sheet(id) => *id,
                    _ => return RefEdit::Keep,
                };
                if t == sheet {
                    let rect = match *cref {
                        CRef::Cols { c0, c1 } => {
                            let c = |rc: Rc| rc.resolve(host.col, MAX_COLS, false);
                            c(c0)
                                .zip(c(c1))
                                .map(|(a, b)| Rect::new(0, a.min(b), MAX_ROWS - 1, a.max(b)))
                        }
                        CRef::Rows { r0, r1 } => {
                            let r = |rc: Rc| rc.resolve(host.row, MAX_ROWS, false);
                            r(r0)
                                .zip(r(r1))
                                .map(|(a, b)| Rect::new(a.min(b), 0, a.max(b), MAX_COLS - 1))
                        }
                        _ => cref_rect(cref, host),
                    };
                    if let Some(r) = rect {
                        if r.intersects(&area) {
                            let y = r.r0.max(area.r0);
                            first = Some(first.map_or(y, |f: u32| f.min(y)));
                        }
                    }
                }
                RefEdit::Keep
            });
        }
        first
    }
}
