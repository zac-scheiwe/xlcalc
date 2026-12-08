use std::cmp::Ordering;
use std::sync::Arc;
use xlcalc_calc::calc_notes::Command;

use crate::edit::structure::refs_untouched;
use crate::Workbook;
use xlcalc_calc::calc;
use xlcalc_calc::functions::arrays::collate;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::style::{CellColor, Pattern};
use xlcalc_core::Value;
use xlcalc_formula::edit_geom::map_refs;
use xlcalc_formula::formula::{CRef, Formula, Rc, SheetRef};
use xlcalc_model::workbook::tables::TableKey;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError, Entry, FormulaText, Selection};

pub(crate) type MovedCell = Result<Value, (Arc<Formula>, FormulaText, Value, Option<(u32, u32)>)>;

#[derive(Clone, Copy, Debug)]
pub struct SortKey {
    pub index: u32,

    pub descending: bool,

    pub color: Option<SortColor>,
}

#[derive(Clone, Copy, Debug)]
pub struct SortColor {
    pub font: bool,

    pub rgb: Option<u32>,
}

#[derive(Clone, Debug, Default)]
pub struct SortSpec {
    pub keys: Vec<SortKey>,

    pub header: bool,

    pub by_columns: bool,

    pub match_case: bool,

    pub custom: Vec<Vec<String>>,

    pub text_as_number: Vec<bool>,
}

fn rank(v: &Value) -> u8 {
    match v {
        Value::Number(_) => 0,
        Value::Text(_) => 1,
        Value::Bool(_) => 2,
        Value::Error(_) => 3,

        Value::Array(_) => 4,
        _ => 5,
    }
}

fn cmp_asc(a: &Value, b: &Value, match_case: bool) -> Ordering {
    match (a, b) {
        (Value::Number(x), Value::Number(y)) => x.partial_cmp(y).unwrap_or(Ordering::Equal),
        (Value::Text(x), Value::Text(y)) => {
            if match_case {
                collate::compare_match_case(x, y)
            } else {
                collate::compare(x, y)
            }
        }
        (Value::Bool(x), Value::Bool(y)) => x.cmp(y),
        _ => rank(a).cmp(&rank(b)),
    }
}

fn list_pos(v: &Value, list: &[String], match_case: bool) -> Option<usize> {
    let Value::Text(t) = v else {
        return None;
    };
    list.iter().position(|e| {
        if match_case {
            e == t.as_ref()
        } else {
            e.to_lowercase() == t.to_lowercase()
        }
    })
}

fn cmp_key(a: &Value, b: &Value, desc: bool, match_case: bool, list: &[String]) -> Ordering {
    let (ab, bb) = (rank(a) == 5, rank(b) == 5);
    if ab || bb {
        return ab.cmp(&bb);
    }
    let o = if list.is_empty() {
        cmp_asc(a, b, match_case)
    } else {
        match (list_pos(a, list, match_case), list_pos(b, list, match_case)) {
            (Some(x), Some(y)) => x.cmp(&y),
            (Some(_), None) => Ordering::Less,
            (None, Some(_)) => Ordering::Greater,
            (None, None) => cmp_asc(a, b, match_case),
        }
    };
    if desc {
        o.reverse()
    } else {
        o
    }
}

fn move_axis(a: Rc, b: Rc, host: u32, max: u32) -> Option<(Rc, Rc)> {
    let pos = |x: Rc| {
        if x.abs {
            x.v as i64
        } else {
            host as i64 + x.v as i64
        }
    };
    let (pa, pb) = (pos(a), pos(b));
    let (lo, hi) = (pa.min(pb), pa.max(pb));
    if hi < 0 || lo >= max as i64 {
        return None;
    }
    let enc = |p: i64, x: Rc| {
        if x.abs {
            Rc {
                v: p as i32,
                abs: true,
            }
        } else {
            Rc {
                v: (p - host as i64) as i32,
                abs: false,
            }
        }
    };
    Some((enc(lo.max(0), a), enc(hi.min(max as i64 - 1), b)))
}

pub(crate) fn move_ref(cref: &CRef, to: CellAddr) -> Option<CRef> {
    Some(match *cref {
        CRef::Cell { row, col } => {
            let (r, _) = move_axis(row, row, to.row, MAX_ROWS)?;
            let (c, _) = move_axis(col, col, to.col, MAX_COLS)?;
            let pos = |x: Rc, h: u32| {
                if x.abs {
                    x.v as i64
                } else {
                    h as i64 + x.v as i64
                }
            };

            if pos(row, to.row) < 0
                || pos(row, to.row) >= MAX_ROWS as i64
                || pos(col, to.col) < 0
                || pos(col, to.col) >= MAX_COLS as i64
            {
                return None;
            }
            CRef::Cell { row: r, col: c }
        }
        CRef::Area { r0, c0, r1, c1 } => {
            let (r0, r1) = move_axis(r0, r1, to.row, MAX_ROWS)?;
            let (c0, c1) = move_axis(c0, c1, to.col, MAX_COLS)?;
            CRef::Area { r0, c0, r1, c1 }
        }
        CRef::Cols { c0, c1 } => {
            let (c0, c1) = move_axis(c0, c1, to.col, MAX_COLS)?;
            CRef::Cols { c0, c1 }
        }
        CRef::Rows { r0, r1 } => {
            let (r0, r1) = move_axis(r0, r1, to.row, MAX_ROWS)?;
            CRef::Rows { r0, r1 }
        }
    })
}

pub(crate) fn retarget(cref: &CRef, dr: i64, dc: i64) -> CRef {
    let mv = |x: Rc, d: i64| {
        if x.abs {
            x
        } else {
            Rc {
                v: (x.v as i64 - d) as i32,
                abs: false,
            }
        }
    };
    match *cref {
        CRef::Cell { row, col } => CRef::Cell {
            row: mv(row, dr),
            col: mv(col, dc),
        },
        CRef::Area { r0, c0, r1, c1 } => CRef::Area {
            r0: mv(r0, dr),
            c0: mv(c0, dc),
            r1: mv(r1, dr),
            c1: mv(c1, dc),
        },
        CRef::Cols { c0, c1 } => CRef::Cols {
            c0: mv(c0, dc),
            c1: mv(c1, dc),
        },
        CRef::Rows { r0, r1 } => CRef::Rows {
            r0: mv(r0, dr),
            r1: mv(r1, dr),
        },
    }
}

struct OutlineScan {
    r0: i64,
    r1: i64,
    low: u32,
    differs: bool,
    subtotal: bool,
}

pub fn sort_order(wb: &Workbook, sheet: SheetId, rect: Rect, spec: &SortSpec) -> Vec<u32> {
    let (lines, skip) = sort_lines(rect, spec);
    let n = lines.saturating_sub(skip);
    let at = |line: u32, key: u32| -> Value {
        let (r, c) = if spec.by_columns {
            (rect.r0 + key, rect.c0 + line)
        } else {
            (rect.r0 + line, rect.c0 + key)
        };
        let a = CellAddr::new(sheet, r, c);
        if let (Some(f), Some(sh)) = (wb.model().formula_at(a), wb.model().sheet(sheet)) {
            if sh.spills.is_blocked(f) {
                return Value::Array(std::sync::Arc::new(xlcalc_core::Array::new(
                    1,
                    1,
                    vec![Value::Blank],
                )));
            }
        }
        wb.book().value(a)
    };
    let theme = &wb.doc().style_table().theme;

    let keyval = |line: u32, k: &SortKey| -> Value {
        let Some(sc) = k.color else {
            return at(line, k.index);
        };
        let (r, c) = if spec.by_columns {
            (rect.r0 + k.index, rect.c0 + line)
        } else {
            (rect.r0 + line, rect.c0 + k.index)
        };
        let st = wb.model().cell_style(CellAddr::new(sheet, r, c));
        let has = if sc.font {
            match st.font.color {
                CellColor::Auto => None,
                c => Some(theme.rgb(c, 0)),
            }
        } else if st.fill.pattern == Pattern::None {
            None
        } else {
            Some(theme.rgb(st.fill.color, 0xFF_FFFF))
        };
        Value::Number(if has == sc.rgb { 0.0 } else { 1.0 })
    };
    let keyvals: Vec<Vec<Value>> = (0..n)
        .map(|i| {
            spec.keys
                .iter()
                .enumerate()
                .map(|(ki, k)| match keyval(skip + i, k) {
                    Value::Text(t) if spec.text_as_number.get(ki) == Some(&true) => {
                        xlcalc_fnlib::coerce::parse_number_text(&t, wb.book().input_env())
                            .map_or(Value::Text(t), |p| Value::Number(p.value))
                    }
                    v => v,
                })
                .collect::<Vec<_>>()
        })
        .collect();

    let prepared: Vec<Vec<Option<xlcalc_core::text::CollateKey>>> =
        if spec.match_case || wb.book().calc.options.no_fast_sort {
            Vec::new()
        } else {
            keyvals
                .iter()
                .map(|row| {
                    row.iter()
                        .enumerate()
                        .map(|(ki, v)| match v {
                            Value::Text(t) if spec.custom.get(ki).is_none_or(|l| l.is_empty()) => {
                                Some(xlcalc_core::text::collate_prepare(t))
                            }
                            _ => None,
                        })
                        .collect()
                })
                .collect()
        };
    let mut order: Vec<u32> = (0..n).collect();
    order.sort_by(|&a, &b| {
        for (ki, k) in spec.keys.iter().enumerate() {
            let (va, vb) = (&keyvals[a as usize][ki], &keyvals[b as usize][ki]);
            let fast = match (va, vb) {
                (Value::Text(x), Value::Text(y)) if !prepared.is_empty() => {
                    match (&prepared[a as usize][ki], &prepared[b as usize][ki]) {
                        (Some(px), Some(py)) => {
                            let o = xlcalc_core::text::collate_compare_keys(x, px, y, py);
                            Some(if k.descending { o.reverse() } else { o })
                        }
                        _ => None,
                    }
                }
                _ => None,
            };
            let o = fast.unwrap_or_else(|| {
                cmp_key(
                    va,
                    vb,
                    k.descending,
                    spec.match_case,
                    spec.custom.get(ki).map_or(&[][..], |l| l.as_slice()),
                )
            });
            if o != Ordering::Equal {
                return o;
            }
        }
        Ordering::Equal
    });
    order
}

fn sort_lines(rect: Rect, spec: &SortSpec) -> (u32, u32) {
    let lines = if spec.by_columns {
        rect.cols()
    } else {
        rect.rows()
    };

    (lines, u32::from(spec.header && !spec.by_columns))
}

fn sort_row_level(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    r: i64,
    rw_mac: i64,
) -> u32 {
    if r < 0 || r >= rw_mac {
        0
    } else {
        model.row_level(sheet, r as u32) - 1
    }
}

fn sort_rw_mac(model: &xlcalc_model::workbook::Model, sheet: SheetId) -> i64 {
    model.view_used_r1(sheet).map_or(0, |r| i64::from(r) + 1)
}

fn sort_outline_scan(wb: &Workbook, sheet: SheetId, sel: Rect) -> OutlineScan {
    let rw_mac = sort_rw_mac(wb.model(), sheet);
    let lv = |r: i64| sort_row_level(wb.model(), sheet, r, rw_mac);
    let (mut r0, mut r1) = (i64::from(sel.r0), i64::from(sel.r1));
    let (mut low, mut at_low, mut differs) = (lv(r0), 1u32, false);
    let mut r = r0 + 1;
    while r <= r1 && (low > 0 || at_low < 2) {
        let l = lv(r);
        if l == low {
            at_low += 1;
        } else if !differs || l < low {
            differs = true;
            if l < low {
                low = l;
                at_low = 1;
            }
        }
        r += 1;
    }
    if !differs {
        return OutlineScan {
            r0,
            r1,
            low,
            differs,
            subtotal: false,
        };
    }
    let test = if wb.doc().outline_settings(sheet).0 {
        while r1 + 1 < rw_mac && lv(r1 + 1) > low {
            r1 += 1;
        }
        while r0 < rw_mac && lv(r0) > low {
            r0 += 1;
        }
        (r0 < r1).then(|| {
            if at_low == 1 && lv(r0 + 1) == low + 1 {
                r0 += 1;
                low += 1;
            }
            (r0, r0 + 1)
        })
    } else {
        while r0 > 0 && lv(r0 - 1) > low {
            r0 -= 1;
        }
        while r1 >= 0 && lv(r1) > low {
            r1 -= 1;
        }
        (r0 < r1).then(|| {
            if at_low == 1 && lv(r1 - 1) == low + 1 {
                r1 -= 1;
                low += 1;
            }
            (r1, r1 - 1)
        })
    };
    let subtotal = test.is_some_and(|(row, next)| {
        let one = Rect {
            r0: row as u32,
            r1: row as u32,
            ..sel
        };
        !crate::edit::subtotal::subtotal_rows(wb, sheet, one).is_empty()
            && !wb.model().row_hidden(sheet, next as u32)
    });
    OutlineScan {
        r0,
        r1,
        low,
        differs,
        subtotal,
    }
}

fn sort_outline_refused(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    cols: bool,
    r0: u32,
    r1: u32,
    low: u32,
) -> bool {
    let lv = |r: u32| line_level0(model, sheet, cols, r);
    let hidden = |r: u32| line_hidden(model, sheet, cols, r);
    let above = summary_first(model, sheet, cols);
    (r0..=r1).any(|r| {
        if above {
            r < r1 && lv(r) <= low && hidden(r) && lv(r + 1) > low
        } else {
            r > r0 && lv(r - 1) > low && lv(r) <= low && hidden(r)
        }
    })
}

fn line_level0(model: &xlcalc_model::workbook::Model, sheet: SheetId, cols: bool, i: u32) -> u32 {
    if cols {
        model.doc().col_outline_level(sheet, i) - 1
    } else {
        model.row_level(sheet, i) - 1
    }
}

fn line_hidden(model: &xlcalc_model::workbook::Model, sheet: SheetId, cols: bool, i: u32) -> bool {
    if cols {
        model.col_hidden(sheet, i)
    } else {
        model.row_hidden(sheet, i)
    }
}

fn summary_first(model: &xlcalc_model::workbook::Model, sheet: SheetId, cols: bool) -> bool {
    let s = model.doc().outline_settings(sheet);
    if cols {
        s.1
    } else {
        s.0
    }
}

fn sort_cl_mac(model: &xlcalc_model::workbook::Model, sheet: SheetId) -> i64 {
    let cells = model
        .sheet(sheet)
        .and_then(|sh| sh.cells.sticky_bounds())
        .map(|b| i64::from(b.c1) + 1);
    let v = model.doc().sheet_doc(sheet);
    let lv = v.and_then(|v| v.col_levels.keys().next_back().map(|&c| i64::from(c) + 1));
    let hid = v.and_then(|v| v.hidden_cols.iter().next_back().map(|&c| i64::from(c) + 1));
    [cells, lv, hid].into_iter().flatten().max().unwrap_or(0)
}

fn sort_outline_scan_cols(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    sel: Rect,
) -> OutlineScan {
    let mac = sort_cl_mac(model, sheet);
    let lv = |c: i64| {
        if c < 0 || c >= mac {
            0
        } else {
            line_level0(model, sheet, true, c as u32)
        }
    };
    let (mut c0, mut c1) = (i64::from(sel.c0), i64::from(sel.c1));
    let first = lv(c0);
    let (mut low, mut differs) = (first, false);
    for c in c0 + 1..=c1.min(mac - 1) {
        let l = lv(c);
        if !differs {
            if l != first {
                differs = true;
                low = first.min(l);
                if low == 0 {
                    break;
                }
            }
        } else {
            low = low.min(l);
        }
    }
    if summary_first(model, sheet, true) {
        while c1 + 1 < mac && lv(c1 + 1) > low {
            c1 += 1;
        }
        while c0 < mac && lv(c0) > low {
            c0 += 1;
        }
    } else {
        while c0 > 0 && lv(c0 - 1) > low {
            c0 -= 1;
        }
        while c1 >= 0 && lv(c1) > low {
            c1 -= 1;
        }
    }
    OutlineScan {
        r0: c0,
        r1: c1,
        low,
        differs,
        subtotal: false,
    }
}

fn adjust_sort_cols(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    rect: Rect,
    mode: Option<u32>,
) -> Option<Rect> {
    let (mut c0, mut c1) = (i64::from(rect.c0), i64::from(rect.c1));
    let skip = |c: i64| {
        model.col_hidden(sheet, c as u32)
            && mode.is_none_or(|m| line_level0(model, sheet, true, c as u32) > m)
    };
    if c0 < c1 {
        while c0 < c1 && skip(c0) {
            c0 += 1;
        }
        while c0 < c1 && skip(c1) {
            c1 -= 1;
        }
    }
    (c0 <= c1 && c1 >= 0).then_some(Rect {
        c0: c0 as u32,
        c1: c1 as u32,
        ..rect
    })
}

fn adjust_sort_rows(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    rect: Rect,
    mode: Option<u32>,
) -> Option<Rect> {
    let rw_mac = sort_rw_mac(model, sheet);
    let (mut r0, mut r1) = (i64::from(rect.r0), i64::from(rect.r1).min(rw_mac - 1));
    let lv = |r: i64| sort_row_level(model, sheet, r, rw_mac);
    let hidden = |r: i64| model.row_hidden(sheet, r as u32);
    if r0 < r1 {
        while r0 < r1 && hidden(r0) && mode.is_none_or(|m| lv(r0) <= m) {
            r0 += 1;
        }
        while r0 < r1 && hidden(r1) && mode.is_none_or(|m| lv(r1) <= m) {
            r1 -= 1;
        }
    }
    (r0 <= r1 && r1 >= 0).then_some(Rect {
        r0: r0 as u32,
        r1: r1 as u32,
        ..rect
    })
}

fn outline_order(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    cols: bool,
    base: u32,
    sorted: &[u32],
    last: u32,
    top: u32,
) -> Vec<u32> {
    let (fl, ll) = (0, (last - base).min(sorted.len() as u32 - 1));
    let mut rank = vec![0usize; sorted.len()];
    for (i, &s) in sorted.iter().enumerate() {
        rank[s as usize] = i;
    }
    let deep = |j: u32| line_level0(model, sheet, cols, base + j) > top;
    let hidden = |j: u32| !deep(j) && line_hidden(model, sheet, cols, base + j);
    let mut keys: Vec<u32> = (fl..=ll).filter(|&j| !deep(j) && !hidden(j)).collect();
    keys.sort_by_key(|&j| rank[j as usize]);
    let above = summary_first(model, sheet, cols);
    let mut order: Vec<u32> = (0..sorted.len() as u32).collect();
    let (mut cursor, mut slot) = (fl, fl);
    for key in keys {
        while cursor <= ll && deep(cursor) {
            cursor += 1;
        }
        while slot <= ll && cursor <= ll && hidden(cursor) {
            order[slot as usize] = cursor;
            slot += 1;
            cursor += 1;
        }
        if slot > ll {
            break;
        }
        let mut block: Vec<u32> = Vec::new();
        if above {
            block.push(key);
            let mut j = key + 1;
            while j <= ll && deep(j) {
                block.push(j);
                j += 1;
            }
        } else {
            let mut j = key;
            while j > fl && deep(j - 1) {
                j -= 1;
            }
            block.extend(j..=key);
        }
        for row in block {
            if slot <= ll {
                order[slot as usize] = row;
                slot += 1;
            }
        }
        cursor += 1;
    }

    while slot <= ll {
        while cursor <= ll && deep(cursor) {
            cursor += 1;
        }
        if cursor > ll || !hidden(cursor) {
            break;
        }
        order[slot as usize] = cursor;
        slot += 1;
        cursor += 1;
    }
    order
}

pub fn sort_table<'a>(
    wb: &mut Workbook,
    key: impl Into<TableKey<'a>>,
    spec: &SortSpec,
) -> Result<RecalcReport, EditError> {
    let key = key.into();
    wb.command(Command::Sort, |wb| sort_table_run(wb, key, spec))
}

pub fn sort_filter(
    wb: &mut Workbook,
    sheet: SheetId,
    rect: Rect,
    spec: &SortSpec,
) -> Result<RecalcReport, EditError> {
    let r = sort_range(wb, sheet, rect, spec);
    if r.is_ok() {
        wb.book_mut().model.view_mut(sheet).filter_sorted = true;
    }
    r
}

fn sort_table_run(
    wb: &mut Workbook,
    key: TableKey<'_>,
    spec: &SortSpec,
) -> Result<RecalcReport, EditError> {
    let ti = wb.model().table_position(key)?;
    let t = &wb.model().tables[ti];
    let (sheet, mut rect) = (t.sheet, t.rect);
    if t.headers {
        rect.r0 += 1;
    }
    if t.totals_row().is_some() {
        rect.r1 -= 1;
    }
    let r = sort_range(wb, sheet, rect, spec);

    if r.is_err() {
        wb.view_sorted(sheet, rect);
    }

    if sheet != wb.model().session.active {
        wb.book_mut()
            .model
            .session
            .selection
            .insert(sheet, Selection::of(&[rect]));
    }
    if r.is_ok() {
        if let Ok(ti) = wb.model().table_position(key) {
            let t = &mut wb.book_mut().model.tables[ti];
            t.sort_state = t.headers && t.show_filter;
        }
    }
    r
}

pub fn sort_range(
    wb: &mut Workbook,
    sheet: SheetId,
    rect: Rect,
    spec: &SortSpec,
) -> Result<RecalcReport, EditError> {
    wb.command(Command::Sort, |wb| {
        let touch = sort_touch_row(wb.model(), sheet, rect);
        let r = sort_range_run(wb, sheet, rect, spec);
        if r.is_ok() {
            wb.doc_mut().drawing_sorted(sheet, rect);
            if let Some(t) = touch {
                wb.doc_mut().view_touch_row(sheet, t);
            }
        }
        r
    })
}

pub fn sort_auto_select(wb: &Workbook, sheet: SheetId, rect: Rect) -> Option<Rect> {
    if let Some(t) = wb
        .model()
        .table_at(CellAddr::new(sheet, rect.r0, rect.c0))
        .filter(|t| t.rect.contains(rect.r1, rect.c1))
    {
        return Some(Rect {
            r1: t.rect.r1 - u32::from(t.totals && t.rect.r1 > t.rect.r0),
            ..t.rect
        });
    }
    if rect.is_cell() || wb.model().merge_area_exact(sheet, rect) {
        return wb.select_for_single_cell(sheet, rect);
    }
    Some(rect)
}

pub fn sort_straddles_table(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    rect: Rect,
) -> bool {
    model.tables.iter().any(|t| {
        t.sheet == sheet
            && t.rect.intersects(&rect)
            && !(t.rect.r0 <= rect.r0
                && rect.r1 <= t.rect.r1
                && t.rect.c0 <= rect.c0
                && rect.c1 <= t.rect.c1)
    })
}

fn sort_touch_row(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    rect: Rect,
) -> Option<u32> {
    let sh = model.sheet(sheet)?;
    let top = rect.r1.min(model.view_used_r1(sheet)?);
    let last = (rect.r0..=top)
        .rev()
        .find(|&r| (rect.c0..=rect.c1).any(|c| sh.cells.get(r, c).is_some()))?;
    let vis = (rect.r0..=last)
        .rev()
        .find(|&r| !model.row_hidden(sheet, r))?;
    Some(vis + 1)
}

fn sort_range_run(
    wb: &mut Workbook,
    sheet: SheetId,
    rect: Rect,
    spec: &SortSpec,
) -> Result<RecalcReport, EditError> {
    if let Some(sh) = wb.book_mut().model.sheet_mut(sheet) {
        sh.spills.note_rows(sh.cells.sticky_bounds().map(|b| b.r1));
        sh.spills.relayout();
        let ids = sh.spills.active_ids();
        xlcalc_calc::calc::snapshot_holes(&mut wb.book_mut(), sheet, &ids);
    }

    if wb
        .model()
        .data_tables
        .iter()
        .any(|t| t.sheet == sheet && t.interior().intersects(&rect))
    {
        return Err(EditError::Compile(
            xlcalc_model::datatable::PART_ERROR.into(),
        ));
    }

    wb.note_cell_format(CellAddr::new(sheet, rect.r0, rect.c0));
    if wb
        .model()
        .tables
        .iter()
        .any(|t| t.sheet == sheet && t.totals)
    {
        wb.snap_totals_before_sort(sheet, rect);
    }
    let r = sort_range_impl(wb, sheet, rect, spec);

    if r.is_ok() {
        let (dr, dc) = match (spec.header, spec.by_columns) {
            (true, false) => (1, 0),
            (true, true) => (0, 1),
            _ => (0, 0),
        };
        if sheet != wb.model().session.active {
            wb.book_mut()
                .model
                .session
                .fill_selected
                .insert(sheet, (rect.r0 + dr, rect.c0 + dc));
        }

        wb.book_mut()
            .model
            .notify_list_select(sheet, rect.r0 + dr, rect.c0 + dc);
    }
    r
}

fn sort_range_impl(
    wb: &mut Workbook,
    sheet: SheetId,
    rect: Rect,
    spec: &SortSpec,
) -> Result<RecalcReport, EditError> {
    let sh = wb.model().sheet(sheet).ok_or(EditError::NoSuchSheet)?;

    if !sh.spills.intersecting(&rect).is_empty() {
        return Err(EditError::Compile(
            "You can't change part of an array.".into(),
        ));
    }
    crate::edit::structure::range_too_large(&rect)?;

    if wb
        .model()
        .merges(sheet)
        .iter()
        .any(|m| xlcalc_model::cse_model::inside(&rect, m))
    {
        return Ok(RecalcReport::default());
    }

    let mut merge_rect = Some(rect);
    if !spec.by_columns {
        let first = rect.r0 + u32::from(spec.header);

        if spec.header && rect.r1 > rect.r0 {
            merge_rect = Some(Rect::new(first, rect.c0, rect.r1, rect.c1));
        }
        if (first..=rect.r1).any(|r| wb.model().row_hidden(sheet, r)) {
            let vis = |r: &u32| !wb.model().row_hidden(sheet, *r);
            merge_rect = (first..=rect.r1)
                .find(vis)
                .zip((first..=rect.r1).rev().find(vis))
                .map(|(a, b)| Rect::new(a, rect.c0, b, rect.c1));
        }
    }

    let mut merge_err = None;
    if let Some(m) = merge_rect {
        if let Err(e) = wb.model().guard_merges_sort(sheet, m) {
            let outlined = !spec.by_columns
                && (rect.r0..=rect.r1).any(|r| wb.model().row_outline_level(sheet, r) > 1);
            if !outlined {
                return Err(e);
            }
            merge_err = Some(e);
        }
    }
    let width = if spec.by_columns {
        rect.rows()
    } else {
        rect.cols()
    };
    if spec.keys.is_empty() || spec.keys.iter().any(|k| k.index >= width) {
        return Err(EditError::Compile("sort key is outside the range".into()));
    }
    let (_, skip) = sort_lines(rect, spec);

    let mut mode = None;
    let given = rect;
    let (mut rect, mut skip) = (rect, skip);
    let outlined = wb
        .doc()
        .sheet_doc(sheet)
        .is_some_and(|v| !v.levels.is_empty());
    let col_outlined = wb
        .doc()
        .sheet_doc(sheet)
        .is_some_and(|v| !v.col_levels.is_empty());
    if spec.by_columns && col_outlined {
        let scan = sort_outline_scan_cols(wb.model(), sheet, rect);
        let moved = scan.r0 != i64::from(rect.c0) || scan.r1 != i64::from(rect.c1);
        if scan.differs || moved {
            if scan.differs
                && scan.r0 <= scan.r1
                && scan.r1 >= 0
                && sort_outline_refused(
                    wb.model(),
                    sheet,
                    true,
                    scan.r0 as u32,
                    scan.r1 as u32,
                    scan.low,
                )
            {
                return Err(EditError::Compile(
                    "Sorry, we can't sort because this list is filtered and grouped".into(),
                ));
            }
            mode = Some(scan.low);
            if scan.r0 <= scan.r1 && scan.r1 >= 0 {
                rect = Rect {
                    c0: scan.r0 as u32,
                    c1: scan.r1 as u32,
                    ..rect
                };
            } else {
                wb.view_sorted(sheet, given);
                return Ok(RecalcReport::default());
            }
        }
    }
    if !spec.by_columns && rect.rows() > skip && outlined {
        let sel = Rect {
            r0: rect.r0 + skip,
            ..rect
        };
        let scan = sort_outline_scan(wb, sheet, sel);
        if scan.subtotal {
            crate::edit::subtotal::remove_subtotal_rows(wb, sheet, sel, false)?;
            if let Some(e) = merge_err.take() {
                return Err(e);
            }
        }
        if scan.differs {
            if scan.r1 < scan.r0 || scan.r1 < 0 {
                wb.view_sorted(sheet, given);
                return Ok(RecalcReport::default());
            }
            let (r0, r1) = (scan.r0 as u32, scan.r1 as u32);
            if sort_outline_refused(wb.model(), sheet, false, r0, r1, scan.low) {
                return Err(EditError::Compile(
                    "Sorry, we can't sort because this list is filtered and grouped".into(),
                ));
            }
            mode = Some(scan.low);
            rect = Rect { r0, r1, ..rect };
            skip = 0;
        }
    }
    if !spec.by_columns {
        let data = Rect {
            r0: rect.r0 + skip,
            ..rect
        };
        match adjust_sort_rows(wb.model(), sheet, data, mode) {
            Some(d) => {
                rect = d;
                skip = 0;
            }
            None => {
                wb.view_sorted(sheet, given);
                return Ok(RecalcReport::default());
            }
        }
    }
    if spec.by_columns {
        match adjust_sort_cols(wb.model(), sheet, rect, mode) {
            Some(d) => rect = d,
            None => {
                wb.view_sorted(sheet, given);
                return Ok(RecalcReport::default());
            }
        }
    }
    let unheaded;
    let spec = if skip == 0 && spec.header {
        unheaded = SortSpec {
            header: false,
            ..spec.clone()
        };
        &unheaded
    } else {
        spec
    };
    let mut order = sort_order(wb, sheet, rect, spec);

    let hidden_line = |line: u32| {
        if spec.by_columns {
            wb.model().col_hidden(sheet, rect.c0 + line)
        } else {
            wb.model().row_hidden(sheet, rect.r0 + line)
        }
    };
    if let Some(e) = merge_err {
        return if mode.is_some() {
            Ok(RecalcReport::default())
        } else {
            Err(e)
        };
    }
    let mut row_moves: Vec<(u32, u32)> = Vec::new();
    let mut col_moves: Vec<(u32, u32)> = Vec::new();
    if let Some(top) = mode.filter(|_| !order.is_empty()) {
        let base = if spec.by_columns {
            rect.c0
        } else {
            rect.r0 + skip
        };
        let last = base + order.len() as u32 - 1;
        let cols = spec.by_columns;
        order = outline_order(wb.model(), sheet, cols, base, &order, last, top);
        let moves: Vec<(u32, u32)> = order
            .iter()
            .enumerate()
            .filter(|&(j, &s)| j as u32 != s)
            .map(|(j, &s)| (base + s, base + j as u32))
            .collect();
        if cols {
            col_moves = moves;
        } else {
            row_moves = moves;
        }
    } else if (0..order.len() as u32).any(|j| hidden_line(skip + j)) {
        let mut vis = order
            .iter()
            .copied()
            .filter(|&s| !hidden_line(skip + s))
            .collect::<Vec<_>>()
            .into_iter();
        order = (0..order.len() as u32)
            .map(|j| {
                if hidden_line(skip + j) {
                    j
                } else {
                    vis.next().unwrap()
                }
            })
            .collect();
    }

    let entries: Vec<(u32, u32, &Entry)> = wb
        .model()
        .sheet(sheet)
        .unwrap()
        .cells
        .iter_rect(rect)
        .collect();
    let width_cols = u64::from(rect.cols());
    let area = u64::from(rect.rows()) * width_cols;
    let dense: Option<Vec<u32>> = (area <= 1 << 22).then(|| {
        let mut g = vec![u32::MAX; area as usize];
        for (i, e) in entries.iter().enumerate() {
            g[((e.0 - rect.r0) as u64 * width_cols + u64::from(e.1 - rect.c0)) as usize] = i as u32;
        }
        g
    });
    let by_pos: rustc_hash::FxHashMap<(u32, u32), usize> = if dense.is_some() {
        Default::default()
    } else {
        entries
            .iter()
            .enumerate()
            .map(|(i, e)| ((e.0, e.1), i))
            .collect()
    };
    let entry_at = |r: u32, c: u32| -> Option<&Entry> {
        match &dense {
            Some(g) => {
                let i = g[((r - rect.r0) as u64 * width_cols + u64::from(c - rect.c0)) as usize];
                (i != u32::MAX).then(|| entries[i as usize].2)
            }
            None => by_pos.get(&(r, c)).map(|&i| entries[i].2),
        }
    };
    let mut plan: Vec<(CellAddr, MovedCell)> = Vec::new();

    let mut sources: rustc_hash::FxHashMap<CellAddr, (xlcalc_model::workbook::FormulaId, i64)> =
        Default::default();
    let mut fmt_pairs: Vec<(CellAddr, CellAddr)> = Vec::new();
    for (j, &src_line) in order.iter().enumerate() {
        let (dst_line, src_line) = (skip + j as u32, skip + src_line);

        for k in 0..width {
            let pos = |line: u32| {
                if spec.by_columns {
                    (rect.r0 + k, rect.c0 + line)
                } else {
                    (rect.r0 + line, rect.c0 + k)
                }
            };
            let (sr, sc) = pos(src_line);
            let (dr, dc) = pos(dst_line);
            let to = CellAddr::new(sheet, dr, dc);
            fmt_pairs.push((CellAddr::new(sheet, sr, sc), to));
            match entry_at(sr, sc) {
                None => plan.push((to, Ok(Value::Blank))),
                Some(Entry::Const(v)) => plan.push((to, Ok(v.clone()))),
                Some(Entry::Formula(fid)) => {
                    let f = wb.model().formula(*fid);
                    let fh = wb.model().hot(*fid);
                    let (dr, dc) = (
                        to.row as i64 - f.addr.row as i64,
                        to.col as i64 - f.addr.col as i64,
                    );
                    let mut moved = |sheet: &SheetRef, cref: &CRef| {
                        if matches!(sheet, SheetRef::Current | SheetRef::Own) {
                            Some(move_ref(cref, to))
                        } else {
                            Some(Some(retarget(cref, dr, dc)))
                        }
                    };

                    let (formula, text) = if !wb.book().calc.options.no_fast_sort
                        && refs_untouched(&f.formula.root, &mut moved)
                    {
                        (f.formula.clone(), FormulaText::Pure)
                    } else {
                        let root = map_refs(&f.formula.root, &mut moved);
                        let text = wb.book().print_node(&root, to);
                        (
                            Arc::new(Formula {
                                root,
                                volatile: f.formula.volatile,
                                dynamic: f.formula.dynamic.clone(),
                                summary: Default::default(),
                            }),
                            FormulaText::Printed(text),
                        )
                    };
                    sources.insert(to, (*fid, fh.seq));
                    plan.push((
                        to,
                        Err((formula, text, f.value_at(f.addr.row, f.addr.col), f.array)),
                    ));
                }
            }
        }
    }
    wb.book_mut().model.fmt_sort_pairs(&fmt_pairs);
    wb.doc_mut().notes_sort_pairs(&fmt_pairs);
    wb.doc_mut().hl_sort_pairs(&fmt_pairs);
    wb.view_sorted(sheet, given);
    if !row_moves.is_empty() {
        wb.view_move_rows(sheet, &row_moves);
    }
    if !col_moves.is_empty() {
        wb.doc_mut().view_move_cols(sheet, &col_moves);
    }
    let mut report = RecalcReport::default();
    let mode = wb.model().settings.mode;

    let used = wb
        .model()
        .sheet(sheet)
        .unwrap()
        .cells
        .sticky_bounds()
        .and_then(|u| u.intersection(&rect))
        .map_or(0, |i| i.rows() as u64 * i.cols() as u64);
    let any_cells = used >= 2;
    wb.book_mut().model.settings.mode = CalcMode::Manual;
    let epoch = wb.book_mut().calc.state.chain_epoch;
    let keep_walk = wb.book_mut().calc.state.walk.in_use();
    wb.book_mut().calc.state.hold_free = true;
    for (to, what) in plan {
        match what {
            Ok(v) => {
                wb.set_value_raw(to, v);
            }
            Err((formula, text, shown, array)) => {
                wb.set_compiled_formula(to, formula, text);

                if let (Some(&(o, seq)), Some(n)) = (sources.get(&to), wb.model().formula_at(to)) {
                    wb.chain_set_seq(n, seq);
                    if o != n && wb.book_mut().calc.state.walk.tracking() {
                        wb.book_mut().calc.state.walk.renamed.push((o, n));
                    }
                }
                if let Some(fid) = wb.model().formula_at(to) {
                    wb.book_mut().model.formula_mut(fid).value = shown;
                    if array == Some((1, 1)) {
                        wb.book_mut().calc.state.topo += 1;
                        wb.book_mut().model.formula_mut(fid).array = array;
                    }
                }
            }
        }
        report.changed.push(to);
    }
    wb.release_held_slots();
    wb.book_mut().model.settings.mode = mode;

    if keep_walk {
        wb.book_mut().calc.state.chain_epoch = epoch;
    }
    if any_cells {
        let r = wb.recalc_point();
        report.evaluations = r.evaluations;
        report.circular = r.circular;
        report.changed.extend(r.changed);
    }
    Ok(calc::finish_report(report))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn outlined() -> (Workbook, SheetId) {
        let mut wb = Workbook::new();
        let s = wb.model().sheet_at(0).id;
        for r in 0..8 {
            wb.set_value(CellAddr::new(s, r, 0), Value::Number(f64::from(r)));
        }
        for (r, l) in [(1, 2), (2, 2), (3, 1), (4, 2), (5, 2), (6, 1)] {
            wb.doc_mut().set_subtotal_levels(s, r, r, Some(l));
        }
        (wb, s)
    }

    #[test]
    fn scan_below_leaves_out_a_lone_grand_total() {
        let (wb, s) = outlined();
        let sc = sort_outline_scan(&wb, s, Rect::new(1, 0, 7, 0));
        assert!(sc.differs);

        assert_eq!((sc.r0, sc.r1, sc.low), (1, 6, 1));
        assert!(!sc.subtotal);
    }

    #[test]
    fn scan_below_grows_up_over_deeper_rows() {
        let (wb, s) = outlined();
        let sc = sort_outline_scan(&wb, s, Rect::new(2, 0, 6, 0));
        assert_eq!((sc.r0, sc.r1, sc.low), (1, 6, 1));
        let flat = sort_outline_scan(&wb, s, Rect::new(4, 0, 5, 0));
        assert!(!flat.differs);
    }

    #[test]
    fn scan_above_grows_down_and_starts_at_a_key_row() {
        let (mut wb, s) = outlined();
        wb.doc_mut().set_outline_settings(s, true, false, false);
        let sc = sort_outline_scan(&wb, s, Rect::new(2, 0, 4, 0));

        assert_eq!((sc.r0, sc.r1, sc.low), (4, 5, 2));
    }

    #[test]
    fn hidden_key_row_after_detail_is_refused() {
        let (mut wb, s) = outlined();
        assert!(!sort_outline_refused(wb.model(), s, false, 1, 6, 1));
        wb.set_rows_hidden(s, 3, 1, true).unwrap();
        assert!(sort_outline_refused(wb.model(), s, false, 1, 6, 1));
    }

    #[test]
    fn adjust_skips_hidden_ends_but_not_deep_ones_in_outline_mode() {
        let (mut wb, s) = outlined();
        wb.set_rows_hidden(s, 1, 1, true).unwrap();
        wb.set_rows_hidden(s, 6, 2, true).unwrap();
        let r = Rect::new(1, 0, 20, 0);
        assert_eq!(
            adjust_sort_rows(wb.model(), s, r, None),
            Some(Rect::new(2, 0, 5, 0))
        );

        assert_eq!(
            adjust_sort_rows(wb.model(), s, r, Some(1)),
            Some(Rect::new(1, 0, 5, 0))
        );
    }

    fn col_outlined() -> (Workbook, SheetId) {
        let mut wb = Workbook::new();
        let s = wb.model().sheet_at(0).id;
        for c in 0..8 {
            wb.set_value(CellAddr::new(s, 0, c), Value::Number(f64::from(c)));
        }
        wb.doc_mut().set_outline_levels(s, false, 1, 3, 2);
        (wb, s)
    }

    #[test]
    fn column_scan_reads_to_the_range_end_and_grows_over_deeper_columns() {
        let (mut wb, s) = col_outlined();

        let sc = sort_outline_scan_cols(wb.model(), s, Rect::new(0, 0, 0, 7));
        assert!((sc.differs, sc.low, sc.r0, sc.r1) == (true, 0, 0, 7));

        let sc = sort_outline_scan_cols(wb.model(), s, Rect::new(0, 1, 0, 3));
        assert!(!sc.differs && (sc.r0, sc.r1) == (1, 3));

        wb.doc_mut().set_outline_settings(s, false, true, false);
        let sc = sort_outline_scan_cols(wb.model(), s, Rect::new(0, 0, 0, 2));
        assert!(sc.differs && (sc.r0, sc.r1) == (0, 3));
    }

    #[test]
    fn adjust_trims_hidden_columns_deeper_than_the_key_level_only_in_outline_mode() {
        let (mut wb, s) = col_outlined();
        wb.set_cols_hidden(s, 3, 1, true);
        wb.set_cols_hidden(s, 7, 1, true);
        let r = Rect::new(0, 0, 0, 7);
        assert_eq!(
            adjust_sort_cols(wb.model(), s, r, None),
            Some(Rect::new(0, 0, 0, 6))
        );

        let r = Rect::new(0, 0, 0, 3);
        assert_eq!(
            adjust_sort_cols(wb.model(), s, r, Some(0)),
            Some(Rect::new(0, 0, 0, 2))
        );
    }
}
