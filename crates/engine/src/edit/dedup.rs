use std::sync::Arc;
use xlcalc_calc::calc_notes::Command;

use crate::edit::sort::{move_ref, retarget, MovedCell};
use crate::Workbook;
use xlcalc_calc::calc;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_formula::edit_geom::map_refs;
use xlcalc_formula::formula::{Formula, SheetRef};
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError, Entry};

#[derive(Clone, Debug, Default)]
pub struct DedupSpec {
    pub columns: Vec<u32>,

    pub header: bool,

    pub header_above: bool,
}

enum Key {
    Blank,

    Text(Vec<u32>),

    Num(f64, Vec<u32>),

    Bool(bool, Vec<u32>),

    Err(usize),
}

impl Key {
    fn rank(&self) -> u8 {
        match self {
            Key::Blank => 0,
            Key::Num(..) => 1,
            Key::Text(_) => 2,
            Key::Bool(..) => 4,
            Key::Err(_) => 5,
        }
    }

    fn text(&self) -> &[u32] {
        match self {
            Key::Text(t) | Key::Num(_, t) | Key::Bool(_, t) => t,
            _ => &[],
        }
    }
}

fn sgn<T: Ord>(a: T, b: T) -> i32 {
    a.cmp(&b) as i32
}

fn cmp_cell(a: &Key, b: &Key) -> i32 {
    let (ra, rb) = (a.rank(), b.rank());
    if ra == rb {
        return match (a, b) {
            (Key::Blank, _) => 0,
            (Key::Num(x, tx), Key::Num(y, ty)) => {
                let (x, y) = (x.to_bits() as i64, y.to_bits() as i64);
                let c = sgn(x, y);
                let c = if x < 0 && y < 0 { -c } else { c };
                if c == 0 && tx != ty {
                    sgn(tx, ty)
                } else {
                    c
                }
            }
            (Key::Bool(x, _), Key::Bool(y, _)) => sgn(x, y),
            (Key::Err(x), Key::Err(y)) => sgn(x, y),
            _ => sgn(a.text(), b.text()),
        };
    }
    if ra == 0 {
        return 1;
    }
    if rb == 0 {
        return -1;
    }
    if ra == 5 {
        return 1;
    }
    if rb == 5 {
        return -1;
    }
    match (ra, rb) {
        (2, 1) => 1,
        (1, 2) => -1,
        _ => sgn(a.text(), b.text()),
    }
}

fn cmp_row(a: &[Key], b: &[Key]) -> i32 {
    a.iter()
        .zip(b)
        .map(|(x, y)| cmp_cell(x, y))
        .find(|&c| c != 0)
        .unwrap_or(0)
}

const TOTAL_FUNCS: [&str; 8] = [
    "SUM",
    "AVERAGE",
    "COUNT",
    "COUNTA",
    "MAX",
    "MIN",
    "SUBTOTAL",
    "AGGREGATE",
];

fn has_total_call(text: &str) -> bool {
    let t = text.to_ascii_uppercase();
    let b: Vec<char> = t.chars().collect();
    let (mut i, mut quote) = (0, false);
    while i < b.len() {
        if b[i] == '"' {
            quote = !quote;
            i += 1;
            continue;
        }
        if !quote && (b[i].is_alphabetic() || b[i] == '_') {
            let s = i;
            while i < b.len() && (b[i].is_alphanumeric() || b[i] == '.' || b[i] == '_') {
                i += 1;
            }
            let name: String = b[s..i].iter().collect();
            let after_ref = s > 0 && matches!(b[s - 1], '!' | '[' | '$');
            if i < b.len() && b[i] == '(' && !after_ref && TOTAL_FUNCS.contains(&name.as_str()) {
                return true;
            }
            continue;
        }
        i += 1;
    }
    false
}

fn generic_error() -> EditError {
    EditError::Compile("Application-defined or object-defined error".into())
}

fn dedup_key(wb: &Workbook, addr: CellAddr) -> Key {
    match wb.book().value(addr) {
        Value::Blank => Key::Blank,
        Value::Text(s) => Key::Text(xlcalc_calc::functions::arrays::collate::key(&s)),
        Value::Number(n) => Key::Num(
            n,
            xlcalc_calc::functions::arrays::collate::key(&wb.book().display_text(addr)),
        ),
        Value::Bool(b) => Key::Bool(
            b,
            xlcalc_calc::functions::arrays::collate::key(if b { "TRUE" } else { "FALSE" }),
        ),
        Value::Error(e) => Key::Err(
            xlcalc_core::XlError::ALL
                .iter()
                .position(|&x| x == e)
                .unwrap_or(99),
        ),
        _ => Key::Blank,
    }
}

fn used_extent(model: &xlcalc_model::workbook::Model, sheet: SheetId) -> Option<Rect> {
    let mut u = model.sheet(sheet)?.cells.sticky_bounds();
    for &(s, r, c) in model.cellfmt.map.keys() {
        if s == sheet {
            u = Some(match u {
                Some(b) => Rect::new(b.r0.min(r), b.c0.min(c), b.r1.max(r), b.c1.max(c)),
                None => Rect::new(r, c, r, c),
            });
        }
    }
    u
}

fn dedup_kept_sorted(wb: &Workbook, sheet: SheetId, rows: &[u32], keys: &[u32]) -> Vec<u32> {
    let mut sorted: Vec<Vec<Key>> = Vec::new();
    let mut kept: Vec<u32> = Vec::new();
    for &r in rows {
        let k: Vec<Key> = keys
            .iter()
            .map(|&c| dedup_key(wb, CellAddr::new(sheet, r, c)))
            .collect();
        let n = sorted.len();
        let pos = if n == 0 || cmp_row(&sorted[n - 1], &k) < 0 {
            Some(n)
        } else {
            let (mut lo, mut hi) = (0, n);
            loop {
                if lo == hi {
                    break Some(lo);
                }
                let mid = lo + (hi - lo) / 2;
                match cmp_row(&sorted[mid], &k) {
                    0 => break None,
                    c if c < 0 => lo = mid + 1,
                    _ => hi = mid,
                }
            }
        };
        if let Some(p) = pos {
            sorted.insert(p, k);
            kept.push(r);
        }
    }
    kept
}

fn dedup_kept_fast(wb: &Workbook, sheet: SheetId, rows: &[u32], keys: &[u32]) -> Option<Vec<u32>> {
    #[derive(PartialEq, Eq, Hash)]
    enum FKey {
        Blank,
        Text(Box<[u32]>),
        Num(u64, Option<Box<[u32]>>),
        Err(usize),
    }
    let k = keys.len();
    let mut cells: Vec<FKey> = Vec::with_capacity(rows.len() * k);
    let mut nums: Vec<(usize, CellAddr)> = Vec::new();
    let mut general = true;
    for &r in rows {
        for &c in keys {
            let addr = CellAddr::new(sheet, r, c);
            cells.push(match wb.book().value(addr) {
                Value::Text(s) => {
                    FKey::Text(xlcalc_calc::functions::arrays::collate::key(&s).into_boxed_slice())
                }
                Value::Number(n) => {
                    general &= wb
                        .model()
                        .number_format(addr)
                        .eq_ignore_ascii_case("general");
                    nums.push((cells.len(), addr));
                    FKey::Num(n.to_bits(), None)
                }
                Value::Bool(_) => return None,
                Value::Error(e) => FKey::Err(
                    xlcalc_core::XlError::ALL
                        .iter()
                        .position(|&x| x == e)
                        .unwrap_or(99),
                ),
                _ => FKey::Blank,
            });
        }
    }
    if !general {
        for (i, addr) in nums {
            if let FKey::Num(_, t) = &mut cells[i] {
                *t = Some(
                    xlcalc_calc::functions::arrays::collate::key(&wb.book().display_text(addr))
                        .into_boxed_slice(),
                );
            }
        }
    }
    use std::hash::BuildHasher;
    let hasher = rustc_hash::FxBuildHasher;
    let mut head: rustc_hash::FxHashMap<u64, u32> =
        rustc_hash::FxHashMap::with_capacity_and_hasher(rows.len(), Default::default());
    let mut next: Vec<u32> = vec![u32::MAX; rows.len()];
    let mut kept = Vec::new();
    for i in 0..rows.len() {
        let row = &cells[i * k..(i + 1) * k];
        let h = hasher.hash_one(row);
        let mut j = head.get(&h).copied().unwrap_or(u32::MAX);
        let mut dup = false;
        while j != u32::MAX {
            if &cells[j as usize * k..(j as usize + 1) * k] == row {
                dup = true;
                break;
            }
            j = next[j as usize];
        }
        if !dup {
            next[i] = head.insert(h, i as u32).unwrap_or(u32::MAX);
            kept.push(rows[i]);
        }
    }
    Some(kept)
}

pub fn remove_duplicates(
    wb: &mut Workbook,
    sheet: SheetId,
    rect: Rect,
    spec: &DedupSpec,
) -> Result<RecalcReport, EditError> {
    wb.command(Command::RemoveDuplicates, |wb| {
        let r = remove_duplicates_run(wb, sheet, rect, spec);

        if r.is_ok()
            && wb
                .model()
                .views
                .get(&sheet)
                .is_some_and(|v| v.adv.is_some())
            && wb
                .model()
                .table_at(CellAddr::new(sheet, rect.r0, rect.c0))
                .is_some()
        {
            wb.view_sorted(sheet, rect);
        }
        r
    })
}

fn dedup_merge_guard(
    model: &xlcalc_model::workbook::Model,
    sheet: SheetId,
    rect: Rect,
    spec: &DedupSpec,
    keys: &[u32],
) -> Result<(), EditError> {
    let data = Rect::new(rect.r0 + u32::from(spec.header), rect.c0, rect.r1, rect.c1);
    if data.r0 >= data.r1 {
        return Ok(());
    }
    for m in model.merges(sheet) {
        let spanned = keys.iter().filter(|&&c| m.c0 <= c && c <= m.c1).count();
        if m.intersects(&data) && spanned > 1 {
            return Err(generic_error());
        }
    }
    model.guard_merges_sort(sheet, data)
}

fn remove_duplicates_run(
    wb: &mut Workbook,
    sheet: SheetId,
    rect: Rect,
    spec: &DedupSpec,
) -> Result<RecalcReport, EditError> {
    wb.model().sheet(sheet).ok_or(EditError::NoSuchSheet)?;
    crate::edit::structure::range_too_large(&rect)?;
    if spec.columns.len() as u32 > rect.cols()
        || spec.columns.iter().any(|&c| c < 1 || c > rect.cols())
    {
        return Err(EditError::Compile(
            "Value does not fall within the expected range.".into(),
        ));
    }

    let mut table = None;
    let mut rect = rect;

    if rect.is_cell() {
        let active = Rect::new(0, 0, 0, 0);
        rect = match wb
            .model()
            .tables
            .iter()
            .find(|t| t.sheet == sheet && t.rect.intersects(&active))
        {
            Some(t) => t.rect,
            None => {
                let reg = wb.book().current_region(sheet, active);
                let sh = wb.model().sheet(sheet).unwrap();
                let mut b: Option<Rect> = None;
                for (r, c, _) in sh.cells.iter_rect(reg) {
                    let p = Rect::new(r, c, r, c);
                    b = Some(b.map_or(p, |b| b.union_bounds(&p)));
                }
                b.ok_or_else(generic_error)?
            }
        };
    }
    for (i, t) in wb.model().tables.iter().enumerate() {
        if t.sheet == sheet && t.rect.intersects(&rect) {
            if !xlcalc_model::cse_model::inside(&rect, &t.rect) {
                return Err(generic_error());
            }
            table = Some(i);
            rect = t.rect;
            if t.totals {
                rect.r1 -= 1;
            }
        }
    }

    if (rect.r0..=rect.r1).any(|r| wb.model().row_outline_level(sheet, r) > 1)
        || (rect.c0..=rect.c1).any(|c| wb.doc().col_outline_level(sheet, c) > 1)
    {
        return Err(EditError::Compile(
                "You cannot remove duplicate information when the range has an outline. To remove duplicates, clear the outline and perform the remove duplicates operation again.".into(),
            ));
    }
    let used = used_extent(wb.model(), sheet);
    let Some(eff) = used.and_then(|u| rect.intersection(&u)) else {
        return Err(generic_error());
    };
    let area = Rect::new(rect.r0, rect.c0, eff.r1, eff.c1.max(rect.c0));
    if !wb
        .model()
        .sheet(sheet)
        .unwrap()
        .spills
        .intersecting(&area)
        .is_empty()
    {
        return Err(xlcalc_model::cse_model::part_of_array());
    }
    for (_, b) in wb.model().array_blocks(sheet) {
        if b.intersects(&area) {
            return Err(xlcalc_model::cse_model::part_of_array());
        }
    }
    let keys: Vec<u32> = spec.columns.iter().map(|&c| rect.c0 + c - 1).collect();
    dedup_merge_guard(wb.model(), sheet, rect, spec, &keys)?;
    if spec.columns.is_empty() {
        return Ok(RecalcReport::default());
    }
    if keys.iter().any(|&c| c > eff.c1) {
        return Err(generic_error());
    }
    let (c0, c1) = (rect.c0, eff.c1);
    let first = rect.r0 + u32::from(spec.header);
    let last = eff.r1;
    if first > last {
        return Ok(RecalcReport::default());
    }

    let sh = wb.model().sheet(sheet).unwrap();
    let mut end = last;
    let total = (c0..=c1).any(|c| match sh.cells.get(last, c) {
        Some(Entry::Formula(fid)) => has_total_call(&wb.book().cell_text(*fid)),
        _ => false,
    });
    if total {
        end = last - 1;
    }
    if end < first {
        return Ok(RecalcReport::default());
    }

    if wb
        .model()
        .sheet(sheet)
        .unwrap()
        .cells
        .iter_rect(Rect::new(first, c0, end, c1))
        .next()
        .is_none()
    {
        return Ok(RecalcReport::default());
    }
    let rows: Vec<u32> = (first..=end).collect();
    let kept: Vec<u32> = match dedup_kept_fast(wb, sheet, &rows, &keys) {
        Some(k) => k,
        None => dedup_kept_sorted(wb, sheet, &rows, &keys),
    };
    if kept.len() == rows.len() {
        return Ok(xlcalc_calc::calc::finish_report(wb.recalc_point()));
    }
    let removed = (rows.len() - kept.len()) as u32;

    wb.note_changed(sheet, &[Rect::new(first, rect.c0, rect.r1, rect.c1)]);

    let band = Rect::new(first, c0, end, c1);
    let entries: Vec<(u32, u32, Entry)> = wb
        .model()
        .sheet(sheet)
        .unwrap()
        .cells
        .iter_rect(band)
        .map(|(r, c, e)| (r, c, e.clone()))
        .collect();
    let by_pos: rustc_hash::FxHashMap<(u32, u32), usize> = entries
        .iter()
        .enumerate()
        .map(|(i, e)| ((e.0, e.1), i))
        .collect();
    let mut plan: Vec<(CellAddr, MovedCell)> = Vec::new();
    let mut fmt_pairs: Vec<(CellAddr, CellAddr)> = Vec::new();
    for (j, &src_row) in kept.iter().enumerate() {
        let dst_row = rows[j];
        if dst_row == src_row {
            continue;
        }
        for c in c0..=c1 {
            let to = CellAddr::new(sheet, dst_row, c);
            fmt_pairs.push((CellAddr::new(sheet, src_row, c), to));
            match by_pos.get(&(src_row, c)).map(|&i| &entries[i].2) {
                None => plan.push((to, Ok(Value::Blank))),
                Some(Entry::Const(v)) => plan.push((to, Ok(v.clone()))),
                Some(Entry::Formula(fid)) => {
                    let f = wb.model().formula(*fid);
                    let (dr, dc) = (
                        to.row as i64 - f.addr.row as i64,
                        to.col as i64 - f.addr.col as i64,
                    );
                    let root = map_refs(&f.formula.root, &mut |s, cref| {
                        if matches!(s, SheetRef::Current | SheetRef::Own) {
                            Some(move_ref(cref, to))
                        } else {
                            Some(Some(retarget(cref, dr, dc)))
                        }
                    });
                    let text = wb.book().print_node(&root, to);
                    plan.push((
                        to,
                        Err((
                            Arc::new(Formula {
                                root,
                                volatile: f.formula.volatile,
                                dynamic: f.formula.dynamic.clone(),
                                summary: Default::default(),
                            }),
                            xlcalc_model::workbook::FormulaText::Printed(text),
                            f.value_at(f.addr.row, f.addr.col),
                            f.array,
                        )),
                    ));
                }
            }
        }
    }
    let vacated = &rows[kept.len()..];
    for &r in vacated {
        for c in c0..=c1 {
            plan.push((CellAddr::new(sheet, r, c), Ok(Value::Blank)));
        }
    }

    let moved: Vec<u32> = (0..kept.len())
        .filter(|&j| kept[j] != rows[j])
        .map(|j| rows[j])
        .collect();
    let doomed: Vec<Rect> = wb
        .model()
        .merges(sheet)
        .into_iter()
        .filter(|m| {
            let cols = c0 <= m.c0 && m.c0 <= c1;
            cols && (moved.contains(&m.r0) || vacated.iter().any(|&r| m.r0 <= r && r <= m.r1))
        })
        .collect();
    for m in doomed {
        wb.remove_merge(sheet, m);
    }
    wb.book_mut().model.fmt_move_pairs(&fmt_pairs);
    for &r in vacated {
        for c in c0..=c1 {
            wb.book_mut()
                .model
                .store_format(CellAddr::new(sheet, r, c), "General");
        }
    }

    let mut report = RecalcReport::default();
    let mode = wb.model().settings.mode;
    wb.book_mut().model.settings.mode = CalcMode::Manual;
    for (to, what) in plan {
        match what {
            Ok(v) => {
                wb.set_value_raw(to, v);
            }
            Err((formula, text, shown, array)) => {
                wb.set_compiled_formula(to, formula, text);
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
    let table_end = table.map(|ti| wb.model().tables[ti].rect.r1);

    let mut table_name = None;
    let mut refs_changed = false;
    let mut refused = None;
    if let Some(ti) = table {
        let name = wb.model().tables[ti].name.clone();
        if wb.model().tables[ti].totals {
            let t = &wb.model().tables[ti];
            let shrunk = Rect::new(t.rect.r0, t.rect.c0, t.rect.r1 - 1 - removed, t.rect.c1);

            if let Err(e) = wb.resize_table(&name, shrunk) {
                refused = Some(e);
            }
        } else {
            let old = wb.model().tables[ti].rect;
            wb.book_mut().model.tables[ti].rect.r1 -= removed;
            refs_changed = wb.shrink_exact_refs(ti, old, removed);
        }
        table_name = Some(name);
    }

    let lost = table.map(|ti| {
        let t = &wb.model().tables[ti];
        let end = table_end.map_or(0, |e| e - removed - u32::from(t.totals));
        let filtered = wb.model().views.get(&sheet).is_some_and(|v| {
            v.filters
                .iter()
                .any(|f| f.table.as_deref() == Some(&t.name))
        });
        let last = if filtered {
            table_end.map_or(end, |e| e.max(end))
        } else {
            end
        };
        (t.rect.r0 + 1, last)
    });
    let lost = lost.filter(|&(a, b)| a <= b);

    let gave_up = table.map(|ti| {
        let t = &wb.model().tables[ti];
        let end = table_end.map_or(0, |e| e - removed - u32::from(t.totals));
        (end + 1, end + removed)
    });

    let list = if spec.header_above && area.r0 > 0 {
        Rect::new(area.r0 - 1, area.c0, area.r1, area.c1)
    } else {
        area
    };
    wb.view_dedup_refilter(sheet, area, list, lost, gave_up);
    wb.book_mut().model.settings.mode = mode;
    if let Some(e) = refused {
        return Err(e);
    }
    if refs_changed {
        let r = wb.relink_and_recalc();
        report.evaluations += r.evaluations;
        report.add_sheets(&r);
        report.changed.extend(r.changed);
    }
    if let Some(name) = table_name {
        let r = wb.table_changed(&name);
        report.evaluations += r.evaluations;
        report.add_sheets(&r);
        report.changed.extend(r.changed);
    } else if mode == CalcMode::Automatic {
        let r = wb.recalc_applied();
        report.evaluations += r.evaluations;
        report.circular = r.circular;
        report.add_sheets(&r);
        report.changed.extend(r.changed);
    }
    Ok(calc::finish_report(report))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fast_path_matches_sorted_search() {
        use xlcalc_core::XlError;
        let mut seed = 12345u64;
        let mut rnd = move |n: u64| {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (seed >> 33) % n
        };
        for case in 0..300 {
            let mut wb = Workbook::new();
            let s = wb.model().sheet_at(0).id;
            let rows = 1 + rnd(60) as u32;
            let cols = 1 + rnd(3) as u32;
            let with_bool = case % 7 == 0;
            let fmt = case % 3 == 0;
            for r in 0..rows {
                for c in 0..cols {
                    let v = match rnd(if with_bool { 9 } else { 8 }) {
                        0 => Value::Blank,
                        1 | 2 => Value::Number(rnd(4) as f64),
                        3 => Value::Number(rnd(3) as f64 / 4.0),
                        4 => Value::text(["a", "A", "b", "B", "ab", ""][rnd(6) as usize]),
                        5 => Value::text(["1", "x y", "X Y", "\u{df}", "ss"][rnd(5) as usize]),
                        6 => Value::Error(if rnd(2) == 0 {
                            XlError::NA
                        } else {
                            XlError::DIV0
                        }),
                        7 => Value::Number(if rnd(2) == 0 { 0.0 } else { -0.0 }),
                        _ => Value::Bool(rnd(2) == 0),
                    };
                    wb.set_value(CellAddr::new(s, r, c), v);
                }
            }
            if fmt {
                for r in 0..rows {
                    if rnd(3) == 0 {
                        let code = ["0", "0.0", "General", "0%"][rnd(4) as usize];
                        wb.set_number_format(s, Rect::new(r, 0, r, 0), code);
                    }
                }
            }
            let keys: Vec<u32> = (0..cols).collect();
            let rs: Vec<u32> = (0..rows).collect();
            let slow = dedup_kept_sorted(&wb, s, &rs, &keys);
            match dedup_kept_fast(&wb, s, &rs, &keys) {
                Some(fast) => assert_eq!(fast, slow, "case {case}"),
                None => assert!(with_bool, "case {case}"),
            }
        }
    }

    #[test]
    fn total_calls() {
        assert!(has_total_call("=SUM(1)"));
        assert!(has_total_call("=1+sum(A1:A3)"));
        assert!(has_total_call("=IF(1,2,SUBTOTAL(9,A1))"));
        assert!(!has_total_call("=SUMIF(A1:A3,1)"));
        assert!(!has_total_call("=\"SUM(\"&A1"));
        assert!(!has_total_call("=MYSUM(1)"));
        assert!(!has_total_call("=ABS(A1)"));
    }

    #[test]
    fn filter_gives_up_rows_only_for_its_own_range() {
        use xlcalc_core::address::{CellAddr, Rect};
        use xlcalc_core::Value;
        use xlcalc_model::view::FilterSpec;
        let run = |dedup: Rect, header: bool, header_above: bool| {
            let mut wb = Workbook::new();
            let s = wb.model().sheet_at(0).id;
            let rows = [("k", 0.0), ("a", 1.0), ("b", 2.0), ("a", 1.0), ("b", 2.0)];
            for (r, (t, n)) in rows.into_iter().enumerate() {
                wb.set_value(CellAddr::new(s, r as u32, 0), Value::text(t));
                let v = if r == 0 {
                    Value::text("n")
                } else {
                    Value::Number(n)
                };
                wb.set_value(CellAddr::new(s, r as u32, 1), v);
            }
            let spec = FilterSpec {
                field: 1,
                criteria1: Some("a"),
                ..FilterSpec::default()
            };
            wb.autofilter(s, Rect::new(0, 0, 4, 1), None, spec).unwrap();
            let spec = DedupSpec {
                columns: vec![1, 2],
                header,
                header_above,
            };
            remove_duplicates(&mut wb, s, dedup, &spec).unwrap();
            wb.model().hidden_rows(s)
        };

        assert_eq!(run(Rect::new(0, 0, 4, 1), true, false), vec![2]);

        assert_eq!(run(Rect::new(1, 0, 4, 1), false, false), vec![2, 3, 4]);

        assert_eq!(run(Rect::new(1, 0, 4, 1), false, true), vec![2]);
    }
}
