use xlcalc::Workbook;
use xlcalc_calc::calc_notes::Command;
use xlcalc_calc::eval::EvalCtx;
use xlcalc_calc::functions::criteria::db::matching_records;
use xlcalc_calc::workbook::Op;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_ROWS};
use xlcalc_core::text::eq_ci;
use xlcalc_core::Value;
use xlcalc_fnlib::types::Area;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError};

#[derive(Clone, Debug)]
pub struct AdvancedFilterSpec {
    pub list: (SheetId, Rect),

    pub criteria: Option<(SheetId, Rect)>,

    pub copy_to: Option<(SheetId, Rect)>,

    pub unique: bool,
}

pub type Filtered = (RecalcReport, Vec<(CellAddr, CellAddr)>);

fn header_name(v: &Value) -> Option<String> {
    match v {
        Value::Text(t) if !t.is_empty() => Some(t.to_string()),
        Value::Number(n) => Some(xlcalc_core::number::format_general(*n)),
        Value::Bool(b) => Some(if *b { "TRUE" } else { "FALSE" }.to_string()),
        _ => None,
    }
}

fn row_key(vals: &[Value]) -> Vec<String> {
    vals.iter()
        .map(|v| match v {
            Value::Text(t) => format!("t{}", t.to_lowercase()),
            Value::Blank => "t".to_string(),
            other => format!("{other:?}"),
        })
        .collect()
}

pub fn advanced_filter(
    wb: &mut Workbook,
    spec: &AdvancedFilterSpec,
) -> Result<Filtered, EditError> {
    wb.command(Command::View, |wb| {
        let mut copied = Vec::new();
        let report = advanced_filter_run(wb, spec, &mut copied)?;
        Ok((report, copied))
    })
}

fn advanced_filter_run(
    wb: &mut Workbook,
    spec: &AdvancedFilterSpec,
    copied: &mut Vec<(CellAddr, CellAddr)>,
) -> Result<RecalcReport, EditError> {
    let bad = || EditError::Compile("AdvancedFilter method of Range class failed".into());
    let (sheet, list) = spec.list;
    wb.model().sheet(sheet).ok_or(EditError::NoSuchSheet)?;
    if list.rows() < 2 {
        return Err(EditError::Compile(
            "This command requires at least two rows of source data".into(),
        ));
    }

    let pass: Vec<bool> = match spec.criteria {
        None => vec![true; (list.rows() - 1) as usize],
        Some((cs, crect)) => {
            let host = CellAddr::new(sheet, list.r0, list.c0);
            let mut ctx = EvalCtx::new(&*wb, host);
            let db = Area { sheet, rect: list };
            let crit = Area {
                sheet: cs,
                rect: crect,
            };
            matching_records(&mut ctx, &db, &crit).map_err(|_| bad())?
        }
    };

    wb.define_filter_name(sheet, "_FilterDatabase", sheet, list, true);
    match spec.criteria {
        Some((cs, crect)) => wb.define_filter_name(sheet, "Criteria", cs, crect, false),
        None => wb.drop_filter_name(sheet, "Criteria"),
    }
    let rows: Vec<u32> = (list.r0 + 1..=list.r1).collect();
    let row_vals = |wb: &Workbook, r: u32, cols: &[u32]| -> Vec<Value> {
        cols.iter()
            .map(|&c| wb.book().value(CellAddr::new(sheet, r, c)))
            .collect()
    };
    match spec.copy_to {
        None => {
            let all: Vec<u32> = (list.c0..=list.c1).collect();
            let mut seen = rustc_hash::FxHashSet::default();
            let keep: Vec<bool> = rows
                .iter()
                .zip(&pass)
                .map(|(&r, &p)| p && (!spec.unique || seen.insert(row_key(&row_vals(wb, r, &all)))))
                .collect();

            let changed = wb.rows_edit(|e| {
                let mut changed = e.drop_range_filter(sheet);
                for (&r, &k) in rows.iter().zip(&keep) {
                    if e.set_row_hidden(sheet, r, !k) {
                        changed.push(r);
                    }
                }
                e.set_advanced_filter(sheet, keep.contains(&false).then_some(list));
                changed
            });
            for &r in changed
                .iter()
                .filter(|&&r| r > list.r0 && r <= list.r1 && !keep[(r - list.r0 - 1) as usize])
            {
                wb.doc_mut().view_touch_row(sheet, r);
            }

            wb.mark_area_dependents(sheet, (list.r0 + 1, list.c0, list.r1, list.c1));
            Ok(wb.view_settle())
        }
        Some((ds, drect)) => {
            wb.rows_edit(|e| e.drop_range_filter(sheet));
            wb.model().sheet(ds).ok_or(EditError::NoSuchSheet)?;
            if ds == sheet
                && drect.r0 <= list.r1
                && drect.r1 >= list.r0
                && drect.c0 <= list.c1
                && drect.c1 >= list.c0
            {
                return Err(bad());
            }
            let names: Vec<Option<String>> = (list.c0..=list.c1)
                .map(|c| header_name(&wb.book().value(CellAddr::new(sheet, list.r0, c))))
                .collect();

            let first = wb.book().value(CellAddr::new(ds, drect.r0, drect.c0));
            let own_headers = drect.is_cell() && first.is_blank();

            if own_headers
                && (1..list.cols()).any(|k| {
                    drect.c0 + k < xlcalc_core::address::MAX_COLS
                        && !wb
                            .book()
                            .value(CellAddr::new(ds, drect.r0, drect.c0 + k))
                            .is_blank()
                })
            {
                return Err(EditError::Compile(
                    "The extract range has a missing or invalid field name.".into(),
                ));
            }
            let mut cols: Vec<(u32, u32)> = Vec::new();
            if own_headers {
                cols.extend((0..list.cols()).map(|j| {
                    let at = names[j as usize].as_deref().and_then(|n| {
                        names
                            .iter()
                            .position(|m| m.as_deref().is_some_and(|m| eq_ci(m, n)))
                    });
                    (list.c0 + at.map_or(j, |a| a as u32), drect.c0 + j)
                }));
            } else {
                let width = if drect.is_cell() { 1 } else { drect.cols() };
                for k in 0..width {
                    let h =
                        header_name(&wb.book().value(CellAddr::new(ds, drect.r0, drect.c0 + k)));
                    let at = h.and_then(|h| {
                        names
                            .iter()
                            .position(|n| n.as_deref().is_some_and(|n| eq_ci(n, &h)))
                    });
                    let Some(at) = at else {
                        return Err(EditError::Compile(
                            "The extract range has a missing or invalid field name.".into(),
                        ));
                    };
                    cols.push((list.c0 + at as u32, drect.c0 + k));
                }
            }
            let srcs: Vec<u32> = cols.iter().map(|c| c.0).collect();
            let mut seen = rustc_hash::FxHashSet::default();
            let out: Vec<u32> = rows
                .iter()
                .zip(&pass)
                .filter(|&(&r, &p)| {
                    p && (!spec.unique || seen.insert(row_key(&row_vals(wb, r, &srcs))))
                })
                .map(|(&r, _)| r)
                .collect();

            let (lo, hi) = (cols[0].1, cols[cols.len() - 1].1);
            wb.define_filter_name(
                sheet,
                "Extract",
                ds,
                Rect::new(drect.r0, lo, drect.r0, hi),
                false,
            );
            let below = Rect::new((drect.r0 + 1).min(MAX_ROWS - 1), lo, MAX_ROWS - 1, hi);
            let old: Vec<(u32, u32)> = wb
                .model()
                .sheet(ds)
                .map(|s| s.cells.iter_rect(below).map(|(r, c, _)| (r, c)).collect())
                .unwrap_or_default();
            let mut report = RecalcReport::default();
            for (r, c) in old {
                let to = CellAddr::new(ds, r, c);
                report.changed.push(to);
                wb.set_value_raw(to, Value::Blank);
            }

            let empty_head = |wb: &Workbook, sc: u32| {
                own_headers
                    && matches!(wb.book().value(CellAddr::new(sheet, list.r0, sc)), Value::Text(ref t) if t.is_empty())
            };
            let cols: Vec<(u32, u32)> = cols
                .iter()
                .copied()
                .filter(|&(sc, _)| !empty_head(wb, sc))
                .collect();
            let mut pairs = Vec::new();
            let mut writes = Vec::new();
            for (k, &r) in out.iter().enumerate() {
                for &(sc, dc) in &cols {
                    let from = CellAddr::new(sheet, r, sc);
                    let to = CellAddr::new(ds, drect.r0 + 1 + k as u32, dc);
                    if to.row >= MAX_ROWS {
                        break;
                    }
                    pairs.push((from, to));
                    writes.push((to, wb.book().value(from)));
                }
            }

            let bad_header = own_headers
                && (list.c0..=list.c1).any(|c| {
                    let a = CellAddr::new(sheet, list.r0, c);
                    wb.model().formula_at(a).is_some()
                        && !matches!(wb.book().value(a), Value::Text(_) | Value::Blank)
                });

            if own_headers {
                let head = Rect::new(list.r0, list.c0, list.r0, list.c1);
                let dst = CellAddr::new(ds, drect.r0, drect.c0);
                let r = wb.with_op(Op::DeferPasteRecalc, bad_header, |wb| {
                    wb.copy_range_with(sheet, head, dst, false)
                })?;
                report.changed.extend(r.changed);
            }
            if bad_header {
                return Err(bad());
            }
            wb.formats_edit(|e| e.move_pairs(&pairs));
            if own_headers {
                copied.extend((0..list.cols()).map(|k| {
                    (
                        CellAddr::new(sheet, list.r0, list.c0 + k),
                        CellAddr::new(ds, drect.r0, drect.c0 + k),
                    )
                }));
            }
            copied.append(&mut pairs);
            for (to, v) in writes {
                report.changed.push(to);
                wb.set_value_raw(to, v);
            }
            if wb.model().settings.mode == CalcMode::Automatic {
                let r = wb.recalc_applied();
                report.evaluations += r.evaluations;
                report.add_sheets(&r);
                report.changed.extend(r.changed);
            }
            Ok(report)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::AdvancedFilterSpec;
    use super::*;
    use xlcalc::Workbook;
    use xlcalc_core::address::{CellAddr, Rect};
    use xlcalc_core::Value;

    #[test]
    fn refused_copy_keeps_source_values_until_recalc() {
        let mut wb = Workbook::new();
        let s = wb.model().sheet_at(0).id;
        let a = |r, c| CellAddr::new(s, r, c);
        wb.set_input(a(0, 0), "k").unwrap();
        wb.set_input(a(0, 1), "=COUNTA(D1:D5)").unwrap();
        wb.set_input(a(0, 3), "x").unwrap();
        wb.set_input(a(1, 3), "y").unwrap();
        for r in 1..3 {
            wb.set_input(a(r, 0), "a").unwrap();
            wb.set_input(a(r, 1), "1").unwrap();
        }
        assert!(matches!(wb.book().value(a(0, 1)), Value::Number(n) if n == 2.0));
        let spec = AdvancedFilterSpec {
            list: (s, Rect::new(0, 0, 2, 1)),
            criteria: None,
            copy_to: Some((s, Rect::cell(9, 5))),
            unique: false,
        };
        assert!(advanced_filter(&mut wb, &spec).is_err());
        let copied = a(9, 6);
        assert!(wb.book().formula_text(copied).is_some());
        assert!(matches!(wb.book().value(copied), Value::Number(n) if n == 2.0));
        wb.set_input(a(20, 20), "1").unwrap();
        assert!(matches!(wb.book().value(copied), Value::Number(n) if n == 0.0));
    }
}
