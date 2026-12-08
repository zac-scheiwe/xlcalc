use crate::workbook::Workbook;
use rustc_hash::FxHashMap;
use xlcalc_core::address::{CellAddr, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_model::cellfmt::Sty;
use xlcalc_model::fmtmove::*;

impl Workbook {
    pub(crate) fn fmt_shift(
        &mut self,
        sheet: SheetId,
        rows: bool,
        at: u32,
        count: u32,
        insert: bool,
        limit: Option<(u32, u32)>,
    ) {
        if rows && limit.is_none() {
            let old = self
                .model
                .cellfmt
                .row_marks
                .get(&sheet)
                .cloned()
                .unwrap_or_default();
            let mut new = std::collections::BTreeMap::new();
            for (r, hard) in old {
                let to = if insert {
                    if r >= at {
                        r + count
                    } else {
                        r
                    }
                } else if r >= at + count {
                    r - count
                } else {
                    r
                };
                let e: &mut bool = new.entry(to).or_insert(hard);
                *e |= hard;
            }
            if insert {
                for r in at.saturating_sub(1)..(at + count).min(MAX_ROWS) {
                    new.insert(r, true);
                }
            }
            if new.is_empty() {
                self.model.cellfmt.row_marks.remove(&sheet);
            } else {
                self.model.cellfmt.row_marks.insert(sheet, new);
            }
        }
        if !self.model.cellfmt.any() {
            return;
        }
        let max = if rows { MAX_ROWS } else { MAX_COLS };

        let map = |i: u32| -> Option<u32> {
            if i < at {
                Some(i)
            } else if insert {
                (i + count < max).then_some(i + count)
            } else if i < at + count {
                None
            } else {
                Some(i - count)
            }
        };
        let along = |k: &(SheetId, u32, u32)| if rows { k.1 } else { k.2 };
        let place = |k: &(SheetId, u32, u32), i: u32| {
            if rows {
                (k.0, i, k.2)
            } else {
                (k.0, k.1, i)
            }
        };
        match limit {
            None => {
                let f = &mut self.model.cellfmt;
                let old = std::mem::take(&mut f.map);
                for (k, v) in old {
                    if k.0 != sheet {
                        f.map.insert(k, v);
                    } else if let Some(i) = map(along(&k)) {
                        f.map.insert(place(&k, i), v);
                    }
                }
                let lines = if rows { &mut f.rows } else { &mut f.cols };
                let old = std::mem::take(lines);
                for (k, v) in old {
                    if k.0 != sheet {
                        lines.insert(k, v);
                    } else if let Some(i) = map(k.1) {
                        lines.insert((k.0, i), v);
                    }
                }
                if insert {
                    self.fmt_zero_lines(sheet, rows, at, count);
                }
            }
            Some((l0, l1)) => self.fmt_shift_cells(sheet, rows, at, count, insert, (l0, l1)),
        }
    }

    pub(crate) fn fmt_shift_rows_multi(
        &mut self,
        sheet: SheetId,
        pts: &xlcalc_formula::edit_geom::Pts,
    ) {
        let old = self
            .model
            .cellfmt
            .row_marks
            .get(&sheet)
            .cloned()
            .unwrap_or_default();
        let mut new = std::collections::BTreeMap::new();
        for (r, hard) in old {
            let e: &mut bool = new.entry(r + pts.before(r)).or_insert(hard);
            *e |= hard;
        }
        for (at, count) in pts.running() {
            for r in at.saturating_sub(1)..(at + count).min(MAX_ROWS) {
                new.insert(r, true);
            }
        }
        if new.is_empty() {
            self.model.cellfmt.row_marks.remove(&sheet);
        } else {
            self.model.cellfmt.row_marks.insert(sheet, new);
        }
        if !self.model.cellfmt.any() {
            return;
        }
        let f = &mut self.model.cellfmt;
        let old = std::mem::take(&mut f.map);
        for (k, v) in old {
            if k.0 == sheet {
                f.map.insert((k.0, k.1 + pts.before(k.1), k.2), v);
            } else {
                f.map.insert(k, v);
            }
        }
        let old = std::mem::take(&mut f.rows);
        for (k, v) in old {
            if k.0 == sheet {
                f.rows.insert((k.0, k.1 + pts.before(k.1)), v);
            } else {
                f.rows.insert(k, v);
            }
        }

        let mut by_row: FxHashMap<u32, Vec<u32>> = FxHashMap::default();
        for k in self.model.cellfmt.map.keys().filter(|k| k.0 == sheet) {
            by_row.entry(k.1).or_default().push(k.2);
        }
        for (at, count) in pts.running() {
            self.fmt_zero_lines_in(sheet, true, at, count, Some(&by_row));
        }
    }
}
impl Workbook {
    fn insert_origin(&self, at: u32, count: u32, max: u32) -> (Option<u32>, u32) {
        let after = (at + count).min(max - 1);
        if self.cmd.insert_format_below {
            (Some(after), at.saturating_sub(1))
        } else {
            (at.checked_sub(1), after)
        }
    }

    fn fmt_zero_lines(&mut self, sheet: SheetId, rows: bool, at: u32, count: u32) {
        self.fmt_zero_lines_in(sheet, rows, at, count, None);
    }

    fn fmt_zero_lines_in(
        &mut self,
        sheet: SheetId,
        rows: bool,
        at: u32,
        count: u32,
        by_row: Option<&FxHashMap<u32, Vec<u32>>>,
    ) {
        let max = if rows { MAX_ROWS } else { MAX_COLS };
        let (Some(src), other) = self.insert_origin(at, count, max) else {
            return;
        };
        let cell = |i: u32, x: u32| {
            if rows {
                CellAddr::new(sheet, i, x)
            } else {
                CellAddr::new(sheet, x, i)
            }
        };

        let mut across: Vec<u32> = match by_row {
            Some(ix) => [src, other]
                .iter()
                .flat_map(|i| ix.get(i).into_iter().flatten().copied())
                .collect(),
            None => self
                .model
                .cellfmt
                .map
                .keys()
                .filter(|k| k.0 == sheet)
                .map(|k| if rows { (k.1, k.2) } else { (k.2, k.1) })
                .filter(|&(i, _)| i == src || i == other)
                .map(|(_, x)| x)
                .collect(),
        };
        across.sort_unstable();
        across.dedup();
        let mut cells = Vec::new();
        for x in across {
            let a = cell(src, x);
            let Some(v) = self.model.fmt_at(a) else {
                continue;
            };
            let after = self.model.fmt_at(cell(other, x));
            let own = self
                .model
                .cellfmt
                .map
                .contains_key(&(a.sheet, a.row, a.col));
            let new = self.model.cellfmt.inherited(v.clone(), after.as_ref());
            if own || new != v {
                cells.push((x, new));
            }
        }
        let f = &mut self.model.cellfmt;
        let lines = if rows { &f.rows } else { &f.cols };
        let after = lines.get(&(sheet, other)).map(|(_, v)| v.clone());
        let line = lines
            .get(&(sheet, src))
            .cloned()
            .map(|(seq, v)| (seq, f.inherited(v, after.as_ref())));
        for i in at..(at + count).min(max) {
            for (x, v) in &cells {
                let a = cell(i, *x);
                self.model
                    .cellfmt
                    .map
                    .insert((a.sheet, a.row, a.col), v.clone());
            }
            if let Some(l) = &line {
                let f = &mut self.model.cellfmt;
                let lines = if rows { &mut f.rows } else { &mut f.cols };
                lines.insert((sheet, i), l.clone());
            }
        }
    }

    fn fmt_shift_cells(
        &mut self,
        sheet: SheetId,
        rows: bool,
        at: u32,
        count: u32,
        insert: bool,
        (l0, l1): (u32, u32),
    ) {
        let max = if rows { MAX_ROWS } else { MAX_COLS };
        let cell = |i: u32, x: u32| {
            if rows {
                CellAddr::new(sheet, i, x)
            } else {
                CellAddr::new(sheet, x, i)
            }
        };

        let f = &self.model.cellfmt;
        let mut last = f
            .map
            .keys()
            .filter(|k| k.0 == sheet && (l0..=l1).contains(&if rows { k.2 } else { k.1 }))
            .map(|k| if rows { k.1 } else { k.2 })
            .max();
        let along_last = (if rows { &f.rows } else { &f.cols })
            .keys()
            .filter(|k| k.0 == sheet)
            .map(|k| k.1)
            .max();
        last = last.max(along_last);
        let Some(last) = last else { return };
        if last < at && !insert {
            return;
        }
        let span = (last.max(at) - at + 1) as u64 * (l1 - l0 + 1) as u64;
        if span > CELL_LIMIT {
            return;
        }

        let end = if insert {
            last.max(at)
        } else {
            (last.max(at) + count).min(max - 1)
        };

        let mut snap: FxHashMap<(u32, u32), Option<Sty>> = FxHashMap::default();
        for i in at..=end {
            for x in l0..=l1 {
                snap.insert((i, x), self.model.fmt_at(cell(i, x)));
            }
        }

        let hi = if insert {
            (end + count).min(max - 1)
        } else {
            end
        };
        for i in at..=hi {
            for x in l0..=l1 {
                let a = cell(i, x);
                self.model.cellfmt.map.remove(&(a.sheet, a.row, a.col));
            }
        }
        for i in at..=end {
            let target = if insert {
                (i + count < max).then_some(i + count)
            } else if i < at + count {
                None
            } else {
                Some(i - count)
            };
            let Some(t) = target else { continue };
            for x in l0..=l1 {
                let f = snap[&(i, x)].clone();
                self.model.put_style(cell(t, x), f);
            }
        }
        if insert {
            let (src, other) = self.insert_origin(at, count, max);
            for x in l0..=l1 {
                let f = src.and_then(|src| {
                    let after = self.model.fmt_at(cell(other, x));
                    self.model
                        .fmt_at(cell(src, x))
                        .map(|v| self.model.cellfmt.inherited(v, after.as_ref()))
                });
                for i in at..(at + count).min(max) {
                    self.model.put_style(cell(i, x), f.clone());
                }
            }
        }
    }
}
