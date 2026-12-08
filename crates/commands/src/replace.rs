use xlcalc::Workbook;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_calc::workbook::Op;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{EditError, Entry};

#[derive(Clone, Debug, Default)]
pub struct ReplaceSpec {
    pub what: String,

    pub with: String,

    pub whole: bool,

    pub match_case: bool,

    pub by_columns: bool,
}

use xlcalc_parser::wildmatch::{compile, match_at};

pub(crate) fn replace_text(text: &str, spec: &ReplaceSpec) -> Option<String> {
    let p = compile(&spec.what);
    if p.is_empty() {
        return (spec.whole && text.is_empty()).then(|| spec.with.clone());
    }
    let t: Vec<char> = text.chars().collect();
    if spec.whole {
        return match_at(&p, &t, 0, spec.match_case, true).map(|_| spec.with.clone());
    }
    let (mut out, mut i, mut hit) = (String::new(), 0, false);
    while i < t.len() {
        match match_at(&p, &t, i, spec.match_case, false) {
            Some(e) if e > i => {
                out.push_str(&spec.with);
                i = e;
                hit = true;
            }
            _ => {
                out.push(t[i]);
                i += 1;
            }
        }
    }
    hit.then_some(out)
}

pub fn replace_range(
    wb: &mut Workbook,
    sheet: SheetId,
    rect: Rect,
    spec: &ReplaceSpec,
) -> Result<RecalcReport, EditError> {
    wb.command(Command::Replace, |wb| {
        replace_range_run(wb, sheet, rect, spec)
    })
}

fn replace_range_run(
    wb: &mut Workbook,
    sheet: SheetId,
    rect: Rect,
    spec: &ReplaceSpec,
) -> Result<RecalcReport, EditError> {
    let sh = wb.model().sheet(sheet).ok_or(EditError::NoSuchSheet)?;
    xlcalc::edit::structure::range_too_large(&rect)?;
    let scope = if rect.is_cell() {
        sh.cells.bounds().unwrap_or(rect)
    } else {
        rect
    };
    let mut cells: Vec<(u32, u32)> = sh.cells.iter_rect(scope).map(|(r, c, _)| (r, c)).collect();

    let filter_mode = wb.model().filter_mode(sheet);
    if filter_mode {
        cells
            .retain(|&(r, c)| !wb.model().row_hidden(sheet, r) && !wb.model().col_hidden(sheet, c));
    }

    if spec.whole && spec.what.is_empty() {
        let area = if rect.is_cell() {
            sh.cells.bounds()
        } else {
            Some(scope)
        };
        if let Some(b) = area {
            for r in scope.r0.max(b.r0)..=scope.r1.min(b.r1) {
                for c in scope.c0.max(b.c0)..=scope.c1.min(b.c1) {
                    if sh.cells.get(r, c).is_none() {
                        cells.push((r, c));
                    }
                }
            }
            cells.sort_unstable();
        }
    }
    if spec.by_columns {
        let hidden = wb.model().hidden_rows(sheet);
        let starts: Vec<u32> = hidden
            .iter()
            .copied()
            .filter(|&h| h == 0 || hidden.binary_search(&(h - 1)).is_err())
            .collect();
        let run_of = |r: u32| -> usize {
            if filter_mode {
                starts.partition_point(|&h| h < r)
            } else {
                0
            }
        };
        let mut keyed: Vec<(usize, u32, u32)> =
            cells.iter().map(|&(r, c)| (run_of(r), c, r)).collect();
        keyed.sort_unstable();
        let first = (run_of(rect.r0), rect.c0, rect.r0);
        let start = keyed.partition_point(|k| *k <= first);
        keyed.rotate_left(start);
        cells = keyed.into_iter().map(|(_, c, r)| (r, c)).collect();
    }
    let mut report = RecalcReport::default();

    let mut changed: Vec<Rect> = Vec::new();

    wb.one_pass(|wb| {
        wb.with_op(Op::ReplaceEntry, true, |wb| {
            for (r, c) in cells {
                let addr = CellAddr::new(sheet, r, c);
                match replace_cell(wb, addr, spec) {
                    Ok(Some(rep)) => {
                        changed.push(Rect::new(r, c, r, c));
                        report.evaluations += rep.evaluations;
                        report.add_sheets(&rep);
                        report.changed.extend(rep.changed);
                        if rep.circular.is_some() {
                            report.circular = rep.circular;
                        }
                    }
                    Ok(None) => {}
                    Err(()) => break,
                }
            }
        })
    });
    wb.note_changed(sheet, &changed);

    if changed.is_empty() {
        report = wb.recalc_point();
    }
    Ok(calc::finish_report(report))
}

pub(crate) fn set_legacy_entry(
    wb: &mut Workbook,
    addr: CellAddr,
    text: &str,
) -> Result<RecalcReport, EditError> {
    if !text.starts_with('=') && wb.is_formula_entry(text) {
        return Ok(wb.set_value(addr, Value::from(text)));
    }
    wb.set_legacy_input(addr, text)
}

fn replace_cell(
    wb: &mut Workbook,
    addr: CellAddr,
    spec: &ReplaceSpec,
) -> Result<Option<RecalcReport>, ()> {
    let Some(entry) = wb
        .model()
        .sheet(addr.sheet)
        .and_then(|s| s.cells.get(addr.row, addr.col))
    else {
        if spec.whole && spec.what.is_empty() && !spec.with.is_empty() {
            return set_legacy_entry(wb, addr, &spec.with)
                .map(Some)
                .map_err(|_| ());
        }
        return Ok(None);
    };
    let (text, formula, array, prefixed) = match entry {
        Entry::Const(v) => {
            let Some(t) = wb.model().const_edit_text(addr, v) else {
                return Ok(None);
            };

            let prefixed = matches!(v, Value::Text(s) if !s.is_empty()
                    && !wb.model().is_text_format(addr)
                    && (s.starts_with('=')
                        || wb.model().apostrophe.get(&addr).is_some_and(|a| a == s)));
            (t, false, None, prefixed)
        }
        Entry::Formula(fid) => {
            let Some(t) = wb.book().legacy_formula_text(addr) else {
                return Ok(None);
            };
            (t, true, wb.model().formula(*fid).array, false)
        }
    };
    let Some(new) = replace_text(&text, spec) else {
        return Ok(None);
    };

    let r = if new.is_empty() && prefixed {
        wb.set_text_prefixed(addr, "")
    } else if new.is_empty() {
        match array {
            Some((rows, cols)) => wb.clear_range(
                addr.sheet,
                Rect::new(addr.row, addr.col, addr.row + rows - 1, addr.col + cols - 1),
            ),
            None => Ok(wb.clear(addr)),
        }
    } else if formula {
        match array {
            Some((rows, cols)) if !new.starts_with('=') => {
                let block = Rect::new(addr.row, addr.col, addr.row + rows - 1, addr.col + cols - 1);
                wb.clear_range(addr.sheet, block).and_then(|mut rep| {
                    for r in block.r0..=block.r1 {
                        for c in block.c0..=block.c1 {
                            let x = set_legacy_entry(wb, CellAddr::new(addr.sheet, r, c), &new)?;
                            rep.add_sheets(&x);
                            rep.changed.extend(x.changed);
                            rep.evaluations += x.evaluations;
                        }
                    }
                    Ok(rep)
                })
            }
            Some((rows, cols)) => wb.set_array_formula(
                addr.sheet,
                Rect::new(addr.row, addr.col, addr.row + rows - 1, addr.col + cols - 1),
                &new,
            ),
            None => set_legacy_entry(wb, addr, &new),
        }
    } else if prefixed {
        wb.set_text_prefixed(addr, &new)
    } else {
        set_legacy_entry(wb, addr, &new)
    };
    match r {
        Ok(rep) => Ok(Some(rep)),
        Err(EditError::Parse(_)) | Err(EditError::Compile(_)) => Err(()),
        Err(_) => Ok(None),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn rt(text: &str, what: &str, with: &str, whole: bool, mc: bool) -> Option<String> {
        replace_text(
            text,
            &ReplaceSpec {
                what: what.into(),
                with: with.into(),
                whole,
                match_case: mc,
                by_columns: false,
            },
        )
    }

    #[test]
    fn literal_and_case() {
        assert_eq!(
            rt("Banana", "an", "_", false, false).as_deref(),
            Some("B__a")
        );
        assert_eq!(rt("Banana", "AN", "_", false, true), None);
        assert_eq!(rt("abc", "ABC", "x", true, false).as_deref(), Some("x"));
        assert_eq!(rt("abcd", "abc", "x", true, false), None);
        assert_eq!(rt("abc", "", "x", false, false), None);
    }

    #[test]
    fn wildcards() {
        assert_eq!(rt("xabcx", "a*", "M", false, false).as_deref(), Some("xM"));
        assert_eq!(
            rt("abcabc", "a*c", "M", false, false).as_deref(),
            Some("MM")
        );
        assert_eq!(rt("a?b", "~?", "!", false, false).as_deref(), Some("a!b"));
        assert_eq!(rt("a*b", "a~*b", "!", true, false).as_deref(), Some("!"));
        assert_eq!(rt("ab", "a?", "M", true, false).as_deref(), Some("M"));
        assert_eq!(rt("abc", "~", "M", false, false), None);
    }
}
