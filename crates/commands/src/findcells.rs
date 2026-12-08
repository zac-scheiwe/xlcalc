use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::Value;
use xlcalc_model::workbook::Entry;
use xlcalc_parser::wildmatch::text_matches;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EndDir {
    Up,
    Down,
    Left,
    Right,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LookIn {
    Formulas,

    Values,

    Comments,
}

#[derive(Clone, Debug)]
pub struct FindSpec {
    pub what: String,
    pub look_in: LookIn,
    pub whole: bool,
    pub by_columns: bool,
    pub backward: bool,
    pub match_case: bool,

    pub in_macro: bool,

    pub cell_only: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SpecialKind {
    Constants(u32),

    Formulas(u32),
    Blanks,
    LastCell,
    Visible,

    Comments,

    Differences { by_col: bool },
}

fn has_content(wb: &Workbook, sheet: SheetId, r: u32, c: u32) -> bool {
    !wb.book().value(CellAddr::new(sheet, r, c)).is_blank()
}

pub fn range_end(wb: &Workbook, sheet: SheetId, row: u32, col: u32, dir: EndDir) -> (u32, u32) {
    let step = |r: u32, c: u32| -> Option<(u32, u32)> {
        match dir {
            EndDir::Up => r.checked_sub(1).map(|r| (r, c)),
            EndDir::Down => (r + 1 < MAX_ROWS).then_some((r + 1, c)),
            EndDir::Left => c.checked_sub(1).map(|c| (r, c)),
            EndDir::Right => (c + 1 < MAX_COLS).then_some((r, c + 1)),
        }
    };
    let Some(mut cur) = step(row, col) else {
        return (row, col);
    };
    if has_content(wb, sheet, row, col) && has_content(wb, sheet, cur.0, cur.1) {
        while let Some(next) = step(cur.0, cur.1) {
            if !has_content(wb, sheet, next.0, next.1) {
                break;
            }
            cur = next;
        }
        return cur;
    }
    loop {
        if has_content(wb, sheet, cur.0, cur.1) {
            return cur;
        }
        match step(cur.0, cur.1) {
            Some(next) => cur = next,
            None => return cur,
        }
    }
}

fn find_text(wb: &Workbook, addr: CellAddr, look_in: LookIn, in_macro: bool) -> String {
    match look_in {
        LookIn::Comments => wb
            .doc()
            .note_at(addr.sheet, addr.row, addr.col)
            .map(|n| n.text.clone())
            .unwrap_or_default(),

        LookIn::Values if in_macro => wb.book().display_text(addr),
        LookIn::Values => wb.book().shown_text(addr),
        LookIn::Formulas => match wb
            .model()
            .sheet(addr.sheet)
            .and_then(|s| s.cells.get(addr.row, addr.col))
        {
            Some(Entry::Const(v)) => wb.model().const_edit_text(addr, v).unwrap_or_default(),
            Some(Entry::Formula(_)) => wb.book().legacy_formula_text(addr).unwrap_or_default(),
            None => wb.book().display_text(addr),
        },
    }
}

pub fn find_cell(
    wb: &Workbook,
    sheet: SheetId,
    areas: &[Rect],
    after: (u32, u32),
    spec: &FindSpec,
) -> Option<(u32, u32)> {
    let notes = spec.look_in == LookIn::Comments;
    let used = if notes {
        Rect::new(0, 0, MAX_ROWS - 1, MAX_COLS - 1)
    } else {
        wb.model().used_range(sheet)?
    };
    let scope: Vec<Rect> = match areas {
        [one] if one.is_cell() && spec.cell_only => vec![one.intersection(&used)]
            .into_iter()
            .flatten()
            .collect(),
        [one] if one.is_cell() => vec![used],
        _ => areas.iter().filter_map(|a| a.intersection(&used)).collect(),
    };

    let grid = (!notes && scope.len() == 1).then(|| scope[0]);
    let mut cells: Vec<(usize, u32, u32)> = Vec::new();
    for (i, a) in scope.iter().enumerate().filter(|_| grid.is_none()) {
        if notes {
            let mut hits: Vec<(u32, u32)> = wb
                .doc()
                .notes(sheet)
                .map(|(k, _)| k)
                .filter(|&(r, c)| a.contains(r, c))
                .collect();
            if spec.by_columns {
                hits.sort_by_key(|&(r, c)| (c, r));
            }
            cells.extend(hits.into_iter().map(|(r, c)| (i, r, c)));
        } else if spec.by_columns {
            for c in a.c0..=a.c1 {
                cells.extend((a.r0..=a.r1).map(|r| (i, r, c)));
            }
        } else {
            for r in a.r0..=a.r1 {
                cells.extend((a.c0..=a.c1).map(|c| (i, r, c)));
            }
        }
    }
    let n = match grid {
        Some(a) => a.rows() as usize * a.cols() as usize,
        None => cells.len(),
    };
    if n == 0 {
        return None;
    }

    let cell_at = |idx: usize| -> (usize, u32, u32) {
        match grid {
            Some(a) if spec.by_columns => {
                let h = a.rows() as usize;
                (0, a.r0 + (idx % h) as u32, a.c0 + (idx / h) as u32)
            }
            Some(a) => {
                let w = a.cols() as usize;
                (0, a.r0 + (idx / w) as u32, a.c0 + (idx % w) as u32)
            }
            None => cells[idx],
        }
    };

    let key = |r: u32, c: u32| if spec.by_columns { (c, r) } else { (r, c) };
    let area_of_after = scope.iter().position(|a| a.contains(after.0, after.1));
    let pos = match area_of_after {
        Some(ai) if notes => {
            let le = |&(i, r, c): &(usize, u32, u32)| (i, key(r, c)) <= (ai, key(after.0, after.1));
            let upto = cells.iter().rposition(le);
            let on = upto.is_some_and(|p| (cells[p].1, cells[p].2) == after);
            match (upto, spec.backward && !on) {
                (Some(p), true) => p + 1,
                (Some(p), false) => p,
                (None, true) => 0,
                (None, false) => n - 1,
            }
        }
        Some(_) if grid.is_some() => {
            let a = scope[0];
            if spec.by_columns {
                (after.1 - a.c0) as usize * a.rows() as usize + (after.0 - a.r0) as usize
            } else {
                (after.0 - a.r0) as usize * a.cols() as usize + (after.1 - a.c0) as usize
            }
        }
        Some(ai) => cells
            .iter()
            .position(|&(i, r, c)| i == ai && (r, c) == after)
            .unwrap_or(0),

        None => {
            let (mut lo, mut hi) = (0, n);
            while lo < hi {
                let mid = lo + (hi - lo) / 2;
                let (_, r, c) = cell_at(mid);
                if key(r, c) < key(after.0, after.1) {
                    lo = mid + 1;
                } else {
                    hi = mid;
                }
            }
            let first_past = lo;
            if spec.backward {
                first_past
            } else {
                (first_past + n - 1) % n
            }
        }
    };
    let filter_mode = wb.model().filter_mode(sheet);
    for k in 1..=n {
        let idx = if spec.backward {
            (pos + n - (k % n)) % n
        } else {
            (pos + k) % n
        };
        let (_, r, c) = cell_at(idx);

        if (spec.look_in == LookIn::Values || filter_mode)
            && (wb.model().row_hidden(sheet, r) || wb.model().col_hidden(sheet, c))
        {
            continue;
        }
        let text = find_text(wb, CellAddr::new(sheet, r, c), spec.look_in, spec.in_macro);

        let hit = if spec.what.is_empty() || text.is_empty() {
            spec.what.is_empty() && text.is_empty()
        } else {
            text_matches(&text, &spec.what, spec.whole, spec.match_case)
        };
        if hit {
            return Some((r, c));
        }
    }
    None
}

pub fn special_cells(
    wb: &Workbook,
    sheet: SheetId,
    areas: &[Rect],
    kind: SpecialKind,
) -> Vec<Rect> {
    let used = wb.model().used_range(sheet);
    if kind == SpecialKind::LastCell {
        let marked = wb.model().used_range_with_formats(sheet);
        let base = wb.model().ever_used(sheet).or(used);
        let last = match (base, marked) {
            (Some(a), Some(b)) => Some(a.union_bounds(&b)),
            (a, b) => a.or(b),
        };
        return last
            .map(|u| vec![Rect::cell(u.r1, u.c1)])
            .unwrap_or_else(|| vec![Rect::cell(0, 0)]);
    }
    let scope: Vec<Rect> = match areas {
        [one] if one.is_cell() && kind == SpecialKind::Comments => {
            vec![Rect::new(0, 0, MAX_ROWS - 1, MAX_COLS - 1)]
        }
        [one] if one.is_cell() => wb.model().ever_used(sheet).or(used).into_iter().collect(),
        _ => areas.to_vec(),
    };
    if kind == SpecialKind::Visible {
        return visible_pieces(wb.model(), sheet, &scope);
    }
    if let SpecialKind::Differences { by_col } = kind {
        return differences(wb, sheet, areas, by_col);
    }
    let mut cells: Vec<Rect> = Vec::new();
    for a in &scope {
        match kind {
            SpecialKind::Blanks => {
                let Some(a) = wb
                    .model()
                    .ever_used(sheet)
                    .or(used)
                    .and_then(|u| a.intersection(&u))
                else {
                    continue;
                };
                for r in a.r0..=a.r1 {
                    for c in a.c0..=a.c1 {
                        if !has_content(wb, sheet, r, c) {
                            cells.push(Rect::cell(r, c));
                        }
                    }
                }
            }
            SpecialKind::Constants(mask) | SpecialKind::Formulas(mask) => {
                let Some(sh) = wb.model().sheet(sheet) else {
                    continue;
                };
                let formulas = matches!(kind, SpecialKind::Formulas(_));
                for (r, c, e) in sh.cells.iter_rect(*a) {
                    let is_formula = matches!(e, Entry::Formula(_));
                    if is_formula != formulas {
                        continue;
                    }
                    let v = wb.book().value(CellAddr::new(sheet, r, c));
                    let bit = match v {
                        Value::Blank => continue,
                        Value::Number(_) => 1,
                        Value::Text(_) => 2,
                        Value::Bool(_) => 4,
                        Value::Error(_) => 16,
                        _ => 1,
                    };
                    if mask & bit != 0 {
                        cells.push(Rect::cell(r, c));
                    }
                }
            }
            SpecialKind::Comments => {
                cells.extend(
                    wb.doc()
                        .notes(sheet)
                        .filter(|((r, c), _)| a.contains(*r, *c))
                        .map(|((r, c), _)| Rect::cell(r, c)),
                );
            }
            SpecialKind::Differences { .. } | SpecialKind::LastCell | SpecialKind::Visible => {}
        }
    }
    xlcalc::edit::trace::coalesce(cells)
}

fn same_content(wb: &Workbook, sheet: SheetId, a: (u32, u32), b: (u32, u32)) -> bool {
    let entry = |p: (u32, u32)| {
        wb.model()
            .sheet(sheet)
            .and_then(|sh| sh.cells.iter_rect(Rect::cell(p.0, p.1)).next().map(|x| x.2))
    };
    match (entry(a), entry(b)) {
        (Some(Entry::Formula(x)), Some(Entry::Formula(y))) => {
            let (fx, fy) = (wb.model().formula(*x), wb.model().formula(*y));
            wb.book().print_node_r1c1(&fx.formula.root, fx.addr)
                == wb.book().print_node_r1c1(&fy.formula.root, fy.addr)
        }
        (Some(Entry::Formula(_)), Some(_)) | (Some(_), Some(Entry::Formula(_))) => false,
        _ => {
            let va = wb.book().value(CellAddr::new(sheet, a.0, a.1));
            let vb = wb.book().value(CellAddr::new(sheet, b.0, b.1));
            match (&va, &vb) {
                (Value::Text(x), Value::Text(y)) => x.to_lowercase() == y.to_lowercase(),
                (Value::Number(x), Value::Number(y)) => x == y,
                (Value::Bool(x), Value::Bool(y)) => x == y,
                (Value::Error(x), Value::Error(y)) => x == y,
                (Value::Blank, Value::Blank) => true,
                _ => false,
            }
        }
    }
}

fn differences(wb: &Workbook, sheet: SheetId, areas: &[Rect], by_col: bool) -> Vec<Rect> {
    let Some(first) = areas.first() else {
        return Vec::new();
    };
    if areas.len() == 1 && first.is_cell() {
        return Vec::new();
    }
    let Some(used) = wb.model().used_range(sheet) else {
        return Vec::new();
    };
    let mut cells = Vec::new();
    for a in areas {
        let Some(a) = a.intersection(&used) else {
            continue;
        };
        for r in a.r0..=a.r1 {
            for c in a.c0..=a.c1 {
                let reference = if by_col { (first.r0, c) } else { (r, first.c0) };
                if (r, c) != reference && !same_content(wb, sheet, (r, c), reference) {
                    cells.push(Rect::cell(r, c));
                }
            }
        }
    }
    xlcalc::edit::trace::coalesce(cells)
}

fn visible_pieces(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    areas: &[Rect],
) -> Vec<Rect> {
    let mut out = Vec::new();
    for a in areas {
        let runs = |lo: u32, hi: u32, hidden: &dyn Fn(u32) -> bool| {
            let mut v: Vec<(u32, u32)> = Vec::new();
            for i in lo..=hi {
                if hidden(i) {
                    continue;
                }
                match v.last_mut() {
                    Some(l) if l.1 + 1 == i => l.1 = i,
                    _ => v.push((i, i)),
                }
            }
            v
        };
        let rows = runs(a.r0, a.r1, &|r| model.row_hidden(sheet, r));
        let cols = runs(a.c0, a.c1, &|c| model.col_hidden(sheet, c));
        for &(r0, r1) in &rows {
            for &(c0, c1) in &cols {
                out.push(Rect::new(r0, c0, r1, c1));
            }
        }
    }
    out
}
