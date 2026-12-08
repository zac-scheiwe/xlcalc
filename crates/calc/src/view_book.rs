use xlcalc_model::view::*;

use xlcalc_core::address::{in_grid, CellAddr, Rect, SheetId, MAX_ROWS};
use xlcalc_core::Value;
impl crate::host::BookRef<'_> {
    pub fn autofilter_object_mode(&self, sheet: SheetId, table: Option<&str>) -> bool {
        let (r, c) = self.sheet_sel(sheet);
        let at = table.map(str::to_string).or_else(|| {
            self.model
                .table_at(CellAddr::new(sheet, r, c))
                .filter(|t| t.headers && t.show_filter)
                .map(|t| t.name.clone())
        });
        match at {
            Some(t) => self.model.table_filter_has_crit(sheet, &t),
            None => self.model.range_filter_has_crit(sheet),
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn sheet_sel(&self, sheet: SheetId) -> (u32, u32) {
        self.model
            .session
            .selection
            .get(&sheet)
            .map_or((0, 0), |s| s.active)
    }
}
impl crate::host::BookRef<'_> {
    pub fn current_region(&self, sheet: SheetId, rect: Rect) -> Rect {
        self.current_region_in(sheet, rect, 0, xlcalc_core::address::MAX_COLS - 1, false)
    }
}
impl crate::host::BookRef<'_> {
    pub fn current_region_in(
        &self,
        sheet: SheetId,
        rect: Rect,
        lo: u32,
        hi: u32,
        step_merges: bool,
    ) -> Rect {
        let mut b = rect;
        let nb = self.nonblank_cells(sheet);
        loop {
            let mut grew = false;
            let (r0, r1, c0, c1) = (
                b.r0.saturating_sub(1),
                (b.r1 + 1).min(MAX_ROWS - 1),
                b.c0.saturating_sub(1).max(lo),
                (b.c1 + 1).min(hi),
            );

            while b.r0 > 0 && nb.row_any(b.r0 - 1, c0, c1) {
                b.r0 -= 1;
                grew = true;
            }
            while b.r1 + 1 < MAX_ROWS && nb.row_any(b.r1 + 1, c0, c1) {
                b.r1 += 1;
                grew = true;
            }
            if b.c0 > lo && nb.col_any(b.c0 - 1, r0, r1) {
                b.c0 -= 1;
                grew = true;
            }
            if b.c1 < hi && nb.col_any(b.c1 + 1, r0, r1) {
                let border = b.c1 + 1;
                b.c1 = border;
                if step_merges {
                    if let Some(row) = nb.col_find(border, r0, r1) {
                        b.c1 = self.step_row_right(sheet, row, border, hi);
                    }
                }
                grew = true;
            }
            if !grew {
                return b;
            }
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn step_row_right(&self, sheet: SheetId, row: u32, border: u32, hi: u32) -> u32 {
        let mut c = border + 1;
        while c <= hi {
            if self.nonblank(sheet, row, c) {
                c += 1;
                continue;
            }
            match self.model.merge_at(CellAddr::new(sheet, row, c)) {
                Some(m) if self.nonblank(sheet, m.r0, m.c0) => c = m.c1 + 1,
                _ => break,
            }
        }
        c - 1
    }
}
impl<'a> crate::host::BookRef<'a> {
    pub fn nonblank(&self, sheet: SheetId, r: u32, c: u32) -> bool {
        !self.value(CellAddr::new(sheet, r, c)).is_blank()
    }

    pub fn nonblank_cells(&self, sheet: SheetId) -> NonBlank<'_, 'a> {
        let store = self
            .model
            .sheet(sheet)
            .filter(|s| s.spills.is_empty() && !self.model.ext_const_closed(sheet))
            .map(|s| &s.cells);
        NonBlank {
            book: self,
            sheet,
            store,
        }
    }
}

pub struct NonBlank<'r, 'a> {
    book: &'r crate::host::BookRef<'a>,
    sheet: SheetId,
    store: Option<&'r xlcalc_model::workbook::CellStore>,
}
impl NonBlank<'_, '_> {
    const MASK: u32 = (1 << xlcalc_model::workbook::BLOCK_BITS) - 1;

    #[inline]
    fn entry(&self, e: Option<&xlcalc_model::workbook::Entry>, r: u32, c: u32) -> bool {
        match e {
            None => false,
            Some(xlcalc_model::workbook::Entry::Const(v)) => !v.is_blank(),
            Some(xlcalc_model::workbook::Entry::Formula(_)) => self.book.nonblank(self.sheet, r, c),
        }
    }

    #[inline]
    pub fn at(&self, r: u32, c: u32) -> bool {
        match self.store {
            Some(st) if in_grid(r, c) => self.entry(st.get(r, c), r, c),
            _ => self.book.nonblank(self.sheet, r, c),
        }
    }

    pub fn row_any(&self, r: u32, c0: u32, c1: u32) -> bool {
        (c0..=c1).any(|c| self.at(r, c))
    }

    pub fn col_any(&self, c: u32, r0: u32, r1: u32) -> bool {
        self.col_find(c, r0, r1).is_some()
    }

    pub fn col_find(&self, c: u32, r0: u32, r1: u32) -> Option<u32> {
        if r0 > r1 {
            return None;
        }
        let Some(st) = self.store.filter(|_| in_grid(r1, c)) else {
            return (r0..=r1).find(|&r| self.at(r, c));
        };
        let bits = xlcalc_model::workbook::BLOCK_BITS;
        let mut r = r0;
        loop {
            let end = (r | Self::MASK).min(r1);
            if let Some(b) = st.block(r, c).filter(|b| b.count > 0) {
                for row in r..=end {
                    if self.entry(b.cells[(row & Self::MASK) as usize].as_ref(), row, c) {
                        return Some(row);
                    }
                }
            }
            if end == r1 {
                return None;
            }
            r = ((end >> bits) + 1) << bits;
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn sheet_autofilter_missing(&self, sheet: SheetId) -> bool {
        let Some(v) = self.model.views.get(&sheet) else {
            return true;
        };
        let (r, c) = self.sheet_sel(sheet);
        !v.filters.iter().any(|f| f.table.is_none())
            && self
                .model
                .table_at(CellAddr::new(sheet, r, c))
                .is_none_or(|t| !(t.headers && t.show_filter))
    }
}
impl crate::host::BookRef<'_> {
    pub fn autofilter_view(&self, sheet: SheetId, table: Option<&str>) -> Option<FilterView> {
        let filters = self.model.views.get(&sheet).map_or(&[][..], |v| &v.filters);
        let range = || filters.iter().find(|f| f.table.is_none());
        let t = match table {
            Some(name) => Some(self.model.table_on(sheet, name)?),
            None if range().is_some() => None,
            None => {
                let (r, c) = self.sheet_sel(sheet);
                Some(self.model.table_at(CellAddr::new(sheet, r, c))?)
            }
        };
        let f = match t {
            Some(t) if !(t.headers && t.show_filter) => return None,
            Some(t) => filters
                .iter()
                .find(|f| f.table.as_deref().is_some_and(|n| n == t.name)),
            None => range(),
        };
        let rect = match (f, t) {
            (Some(f), _) => self.model.filter_rect(sheet, f)?,
            (None, t) => {
                let t = t?;
                let mut rect = t.rect;
                rect.r1 -= u32::from(t.totals);
                rect
            }
        };
        let fields = (0..rect.cols())
            .map(|i| {
                let f = f?;
                let cc = f.crit.get(&i)?;
                Some(self.col_view(sheet, rect, i, cc, f.extra.value(cc)))
            })
            .collect();
        Some(FilterView { rect, fields })
    }
}
impl crate::host::BookRef<'_> {
    fn col_view(
        &self,
        sheet: SheetId,
        rect: Rect,
        field: u32,
        cc: &ColCrit,
        held: Option<f64>,
    ) -> ColView {
        let text = |s: &str| {
            if s.starts_with(['=', '<', '>']) {
                criterion_readback(s)
            } else {
                format!("={s}")
            }
        };
        let c1 = cc.c1.clone().unwrap_or_default();
        match cc.op.as_deref() {
            Some(op @ ("top10" | "bottom10" | "top10pct" | "bottom10pct")) => {
                let col = rect.c0 + field;
                let nums: Vec<f64> = (rect.r0 + 1..=rect.r1)
                    .filter_map(|r| match self.value(CellAddr::new(sheet, r, col)) {
                        Value::Number(x) => Some(x),
                        _ => None,
                    })
                    .collect();
                let n: f64 = c1.trim().parse().unwrap_or(0.0);

                let thr = held.or_else(|| top_threshold(nums, op, n));
                let shown = match thr {
                    Some(t) => format!(
                        "{}{}",
                        if op.starts_with("top") { ">=" } else { "<=" },
                        xlcalc_core::number::format_general(t)
                    ),
                    None => c1,
                };
                ColView {
                    c1: shown,
                    op: cc.op_code,
                    c2: None,
                    values: Vec::new(),
                }
            }
            Some("dategroups") => ColView {
                c1: String::new(),
                op: 0,
                c2: None,
                values: Vec::new(),
            },
            Some("values") if c1 == VALUES_NONE => ColView {
                c1: String::new(),
                op: 0,
                c2: None,
                values: Vec::new(),
            },
            Some("values") => {
                let items: Vec<String> = c1
                    .split(VALUES_SEP)
                    .map(|i| {
                        if i.is_empty() || i == "=" {
                            "=".to_string()
                        } else {
                            text(i)
                        }
                    })
                    .collect();

                if let (Some(c2), 1) = (cc.c2.as_deref(), items.len()) {
                    ColView {
                        c1: items[0].clone(),
                        op: 1,
                        c2: Some(text(c2)),
                        values: Vec::new(),
                    }
                } else if items.len() <= 2 {
                    ColView {
                        c1: items[0].clone(),
                        op: if items.len() == 1 { 0 } else { 2 },
                        c2: items.get(1).cloned(),
                        values: Vec::new(),
                    }
                } else {
                    ColView {
                        c1: items.first().cloned().unwrap_or_default(),
                        op: 7,
                        c2: None,
                        values: items,
                    }
                }
            }
            Some("icon") => ColView {
                c1: String::new(),
                op: 14,
                c2: None,
                values: Vec::new(),
            },
            Some("dynamic") => ColView {
                c1,
                op: 11,
                c2: None,
                values: Vec::new(),
            },
            Some(op @ ("cellcolor" | "fontcolor" | "nofill" | "autofont")) => ColView {
                c1,
                op: match op {
                    "cellcolor" => 8,
                    "fontcolor" => 9,
                    "nofill" => 12,
                    _ => 13,
                },
                c2: None,
                values: Vec::new(),
            },
            _ => ColView {
                c1: text(&c1),
                op: cc.op_code,
                c2: cc.c2.as_deref().map(text),
                values: Vec::new(),
            },
        }
    }
}
