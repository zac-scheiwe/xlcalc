use xlcalc::Workbook;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::colwidth::{ColFit, PivotFit};
use xlcalc_model::workbook::pivot_data::{Ax, Ranges};
use xlcalc_model::workbook::EditError;
use xlcalc_pivot::pivot::render;

pub fn pivot_update(wb: &mut Workbook, ti: usize) -> Result<(), EditError> {
    pivot_update_with(wb, ti, true)
}

pub fn pivot_update_with(wb: &mut Workbook, ti: usize, refit: bool) -> Result<(), EditError> {
    if let Some(name) = wb.doc().pivots.tables.get(ti).map(|t| t.name.clone()) {
        wb.doc_mut().slicer_reload_pivot(&name);
    }
    let (t, lay, rendered) = {
        let t = wb
            .doc()
            .pivots
            .tables
            .get(ti)
            .ok_or(EditError::NoSuchSheet)?
            .clone();
        let mut lay = wb.model().pivot_layouts[ti].clone();
        let c = wb
            .doc()
            .pivots
            .caches
            .get(t.cache)
            .ok_or(EditError::NoSuchSheet)?;
        let r = render(&t, c);

        if lay.row0 < r.top {
            lay.row0 = r.top;
        }

        let mut stored = lay.clone();
        stored.layout = Some(r.clone());
        wb.pivot_set_layout(ti, stored);
        (t, lay, r)
    };
    let wb_fmts: Vec<String> = match wb.doc().pivots.caches.get(t.cache) {
        Some(c) => (0..t.data.len())
            .map(|d| wb.model().pivot_data_format(&t, c, d))
            .collect(),
        None => Vec::new(),
    };
    let value_cells: Vec<(u32, u32, usize)> = rendered
        .value_keys
        .iter()
        .map(|vk| (vk.row, vk.col, vk.data))
        .collect();
    let wb_fmt = wb_fmts.first().cloned().unwrap_or_default();

    let label_fmts: Vec<(Vec<f64>, String)> = match wb.doc().pivots.caches.get(t.cache) {
        Some(c) => t
            .rows
            .iter()
            .chain(t.cols.iter())
            .filter_map(|ax| match ax {
                Ax::Field(f) => Some(*f),
                Ax::Values => None,
            })
            .filter_map(|f| {
                let at = CellAddr::new(c.sheet, c.rect.r0 + 1, c.rect.c0 + f as u32);
                let fmt = wb.model().number_format(at).to_string();
                (fmt != "General").then(|| {
                    let nums = c.fields[f]
                        .items
                        .iter()
                        .filter_map(|i| match i.value {
                            Value::Number(n) => Some(n),
                            _ => None,
                        })
                        .collect();
                    (nums, fmt)
                })
            })
            .collect(),
        None => Vec::new(),
    };
    wb.command(Command::Pivot, |wb| {
        let sheet = lay.sheet;
        let new_written = Rect::new(
            lay.row0 - rendered.top,
            lay.col0,
            lay.row0 - rendered.top + rendered.rows.saturating_sub(1),
            lay.col0 + rendered.cols.saturating_sub(1),
        );
        let mut place = wb.model().pivot_layouts[ti].clone();
        place.written = Some(new_written);
        wb.pivot_set_layout(ti, place);
        if let Some(old) = lay.written {
            let _ = wb.clear_range(sheet, old);
            if let Some(body) = t.ranges.data_body {
                wb.set_number_format(sheet, body, "General");
            }
            wb.formats_edit(|e| {
                e.apply_style_with(sheet, old, &|s: &xlcalc_core::style::Style| {
                    let mut n = s.clone();
                    n.alignment.indent = 0;
                    if n.alignment.horizontal == xlcalc_core::style::HAlign::Left {
                        n.alignment.horizontal = xlcalc_core::style::HAlign::default();
                    }
                    n
                })
            });
        }
        let origin_row = lay.row0 - rendered.top;
        wb.with_op(xlcalc_calc::workbook::Op::PivotWrite, true, |wb| {
            for cell in &rendered.cells {
                wb.set_value(
                    CellAddr::new(sheet, origin_row + cell.row, lay.col0 + cell.col),
                    cell.value.clone(),
                );
            }
        });
        let mut fit: Option<Rect> = None;
        for cell in &rendered.cells {
            let Value::Number(n) = cell.value else {
                continue;
            };
            let in_labels = [rendered.row, rendered.column]
                .iter()
                .flatten()
                .any(|r| (r.r0..=r.r1).contains(&cell.row) && (r.c0..=r.c1).contains(&cell.col));
            if !in_labels {
                continue;
            }
            if let Some((_, fmt)) = label_fmts.iter().find(|(v, _)| v.contains(&n)) {
                let at = Rect::cell(origin_row + cell.row, lay.col0 + cell.col);
                wb.set_number_format_copy(sheet, at, fmt);
                fit = Some(match fit {
                    Some(f) => Rect::new(
                        f.r0.min(at.r0),
                        f.c0.min(at.c0),
                        f.r1.max(at.r1),
                        f.c1.max(at.c1),
                    ),
                    None => at,
                });
            }
        }

        if let Some(f) = fit {
            wb.autofit_columns(sheet, f);
        }
        let abs = |r: Rect| {
            Rect::new(
                origin_row + r.r0,
                lay.col0 + r.c0,
                origin_row + r.r1,
                lay.col0 + r.c1,
            )
        };
        for &(r, lv) in &rendered.indents {
            let at = Rect::cell(origin_row + r, lay.col0);
            wb.formats_edit(|e| {
                e.apply_style_with(sheet, at, &|s: &xlcalc_core::style::Style| {
                    let mut n = s.clone();
                    n.alignment.indent = lv;
                    n.alignment.horizontal = xlcalc_core::style::HAlign::Left;
                    n
                })
            });
        }
        let ranges = Ranges {
            table1: rendered.table1.map(abs),
            table2: Some(abs(Rect::new(
                0,
                0,
                rendered.rows.saturating_sub(1),
                rendered.cols.saturating_sub(1),
            ))),
            row: rendered.row.map(abs),
            column: rendered.column.map(abs),
            data_body: rendered.data_body.map(abs),
            data_label: rendered.data_label.map(abs),
            page: rendered.page.map(abs),
        };
        if t.data.len() == 1 {
            if let Some(body) = ranges.data_body {
                let fmt = wb_fmt.clone();
                if fmt != "General" {
                    wb.set_number_format_copy(sheet, body, &fmt);
                }
            }
        }
        if t.data.len() > 1 {
            for (r, c, d) in &value_cells {
                let fmt = &wb_fmts[*d];
                if fmt != "General" {
                    wb.set_number_format_copy(sheet, Rect::cell(origin_row + r, lay.col0 + c), fmt);
                }
            }
        }
        if refit && t.opts.bools[1] {
            if let Some(whole) = ranges.table2 {
                let attrs: Vec<PivotFit> = rendered
                    .fit
                    .iter()
                    .map(|a| PivotFit {
                        row: origin_row + a.row,
                        col: lay.col0 + a.col,
                        ..*a
                    })
                    .collect();
                let plan = ColFit {
                    compact: rendered.compact,
                    left_cols: rendered.left_cols,
                    levels: rendered.col_levels.clone(),
                };
                wb.autofit_pivot(sheet, whole, &attrs, &plan);
            }
        }
        let mut place = wb.model().pivot_layouts[ti].clone();
        place.written = ranges.table2;
        wb.pivot_set_layout(ti, place);
        wb.doc_mut().pivots.tables[ti].ranges = ranges;
        Ok(())
    })?;

    wb.refresh_getpivotdata();
    Ok(())
}

pub fn pivot_move(
    wb: &mut Workbook,
    ti: usize,
    sheet: SheetId,
    row: u32,
    col: u32,
) -> Result<bool, EditError> {
    let t = wb
        .doc()
        .pivots
        .tables
        .get(ti)
        .ok_or(EditError::NoSuchSheet)?
        .clone();
    let lay = wb.model().pivot_layouts[ti].clone();
    let c = wb
        .doc()
        .pivots
        .caches
        .get(t.cache)
        .ok_or(EditError::NoSuchSheet)?;
    let r = render(&t, c);
    if row < r.top {
        return Ok(false);
    }
    let new = Rect::new(
        row - r.top,
        col,
        row - r.top + r.rows.saturating_sub(1),
        col + r.cols.saturating_sub(1),
    );
    if let Some(k) = wb.model().pivot_meeting(sheet, &new) {
        if k != ti {
            return Ok(false);
        }
    }
    let mut place = lay.clone();
    if lay.sheet != sheet {
        if let Some(old) = lay.written {
            wb.command(Command::Pivot, |wb| {
                let _ = wb.clear_range(lay.sheet, old);
                wb.formats_edit(|e| {
                    e.apply_style_with(lay.sheet, old, &|s: &xlcalc_core::style::Style| {
                        let mut n = s.clone();
                        n.alignment.indent = 0;
                        if n.alignment.horizontal == xlcalc_core::style::HAlign::Left {
                            n.alignment.horizontal = xlcalc_core::style::HAlign::default();
                        }
                        n
                    })
                });
                Ok(())
            })?;
        }
        place.written = None;
        wb.doc_mut().pivots.tables[ti].ranges = Ranges::default();
    }
    place.sheet = sheet;
    place.row0 = row;
    place.col0 = col;
    wb.pivot_set_layout(ti, place);
    pivot_update(wb, ti)?;
    Ok(true)
}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_core::XlError;
    use xlcalc_model::workbook::pivot_data::{
        DataField, Func, Orient, PivotCache, PivotLayout, PivotTable,
    };
    use xlcalc_model::workbook::pivot_query::number_label;

    fn fixture(two: bool) -> (Workbook, usize) {
        let mut wb = Workbook::new();
        let s = wb.model().sheet_at(0).id;
        let recs: [(&str, &str, f64, f64); 5] = [
            ("East", "Apple", 10.0, 1.0),
            ("East", "Plum", 20.0, 2.0),
            ("West", "Apple", 30.0, 3.0),
            ("West", "Plum", 40.0, 4.0),
            ("North America", "Apple", 5.0, 5.0),
        ];
        let rows: Vec<Vec<Value>> = recs
            .iter()
            .map(|r| {
                vec![
                    Value::text(r.0),
                    Value::text(r.1),
                    Value::Number(r.2),
                    Value::Number(r.3),
                ]
            })
            .collect();
        let names = ["Region", "Product", "Sales", "Cost"]
            .iter()
            .map(|n| n.to_string())
            .collect();
        let cache = PivotCache::from_records("", s, names, rows, |v| match v {
            Value::Text(t) => t.to_string(),
            Value::Number(x) => number_label(*x),
            _ => String::new(),
        });
        wb.doc_mut().pivots.caches.push(cache);
        let mut t = PivotTable::create("PivotTable1", 0, 4);
        t.set_orient(0, Orient::Row);
        t.set_orient(1, Orient::Column);
        let df = |src: usize, cap: &str| DataField {
            src,
            caption: cap.to_string(),
            func: Func::Sum,
            numfmt: Some("General".into()),
            show: Default::default(),
        };
        t.fields[2].orient = Orient::Data;
        t.add_data(df(2, "Sum of Sales"));
        if two {
            t.fields[3].orient = Orient::Data;
            t.add_data(df(3, "Sum of Cost"));
        }
        wb.pivot_add(t, PivotLayout::at(s, 0, 0));
        pivot_update(&mut wb, 0).unwrap();
        (wb, 0)
    }

    #[derive(Debug, PartialEq)]
    enum Ans {
        Num(f64),
        Na,
        Ref,
        Other,
    }

    fn name(wb: &Workbook, ti: usize, text: &str) -> Ans {
        match wb.model().get_pivot_data_name(ti, text) {
            Value::Number(x) => Ans::Num(x),
            Value::Error(e) if e == XlError::NA => Ans::Na,
            Value::Error(e) if e == XlError::REF => Ans::Ref,
            _ => Ans::Other,
        }
    }

    fn num(x: f64) -> Ans {
        Ans::Num(x)
    }

    fn err(e: XlError) -> Ans {
        if e == XlError::NA {
            Ans::Na
        } else {
            Ans::Ref
        }
    }

    #[test]
    fn name_syntax_grand_total_and_data_field() {
        let (wb, ti) = fixture(false);

        assert_eq!(name(&wb, ti, ""), num(105.0));

        assert_eq!(name(&wb, ti, "Sales"), num(105.0));
        assert_eq!(name(&wb, ti, "sales"), num(105.0));

        assert_eq!(name(&wb, ti, "Nothing"), err(XlError::NA));
        assert_eq!(name(&wb, ti, "East Nothing"), err(XlError::NA));
        assert_eq!(name(&wb, ti, "   "), err(XlError::NA));
        assert_eq!(name(&wb, ti, "'East"), err(XlError::NA));
    }

    #[test]
    fn name_syntax_items_and_fields() {
        let (wb, ti) = fixture(false);

        assert_eq!(name(&wb, ti, "East"), num(30.0));
        assert_eq!(name(&wb, ti, "Apple"), num(45.0));
        assert_eq!(name(&wb, ti, "East Apple"), num(10.0));
        assert_eq!(name(&wb, ti, "Apple East"), num(10.0));
        assert_eq!(name(&wb, ti, "Region East Product Plum"), num(20.0));
        assert_eq!(name(&wb, ti, "East Plum Sales"), num(20.0));

        assert_eq!(name(&wb, ti, "North America"), num(5.0));
        assert_eq!(name(&wb, ti, "'North America' Apple"), num(5.0));

        assert_eq!(name(&wb, ti, "North America Plum"), num(0.0));

        assert_eq!(name(&wb, ti, "Region[East] Product[Apple]"), num(10.0));
        assert_eq!(name(&wb, ti, "Region['North America']"), num(5.0));
        assert_eq!(name(&wb, ti, "Product[Plum]"), num(60.0));

        assert_eq!(name(&wb, ti, "Region Product[Plum]"), err(XlError::REF));

        assert_eq!(name(&wb, ti, "Region[East,West]"), err(XlError::REF));

        assert_eq!(name(&wb, ti, "'North' America"), err(XlError::NA));

        assert_eq!(name(&wb, ti, "Region[Plum]"), err(XlError::NA));

        assert_eq!(name(&wb, ti, "Region[East;West]"), err(XlError::NA));
    }

    #[test]
    fn name_syntax_positions_and_ranges() {
        let (wb, ti) = fixture(false);

        for text in [
            "Region[1]",
            "Region[+1]",
            "Region[4]",
            "Region[0]",
            "Region[3] Product[2]",
        ] {
            assert_eq!(name(&wb, ti, text), err(XlError::REF), "{text}");
        }
        assert_eq!(name(&wb, ti, "Region[$2]"), err(XlError::NA));

        assert_eq!(name(&wb, ti, "Region['1']"), err(XlError::NA));

        assert_eq!(name(&wb, ti, "Region[East:West]"), err(XlError::REF));
        assert_eq!(name(&wb, ti, "Region[West:West]"), num(70.0));
        assert_eq!(name(&wb, ti, "East:East"), num(30.0));
        assert_eq!(name(&wb, ti, "West:East"), err(XlError::REF));
    }

    #[test]
    fn name_syntax_several_data_fields() {
        let (wb, ti) = fixture(true);

        assert_eq!(name(&wb, ti, ""), err(XlError::REF));
        assert_eq!(name(&wb, ti, "East"), err(XlError::REF));

        assert_eq!(name(&wb, ti, "Sum of Sales"), num(105.0));
        assert_eq!(name(&wb, ti, "Cost"), num(15.0));
        assert_eq!(name(&wb, ti, "East Cost"), num(3.0));
        assert_eq!(name(&wb, ti, "Sum of Cost West Plum"), num(4.0));
        assert_eq!(name(&wb, ti, "Values['Sum of Cost'] East"), num(3.0));

        assert_eq!(name(&wb, ti, "Values[Cost] East"), err(XlError::NA));
    }

    #[test]
    fn name_syntax_item_in_two_fields_is_ambiguous() {
        let mut wb = Workbook::new();
        let s = wb.model().sheet_at(0).id;
        let rows = vec![
            vec![Value::text("x"), Value::text("y"), Value::Number(1.0)],
            vec![Value::text("y"), Value::text("x"), Value::Number(2.0)],
        ];
        let names = ["A", "B", "N"].iter().map(|n| n.to_string()).collect();
        let cache = PivotCache::from_records("", s, names, rows, |v| match v {
            Value::Text(t) => t.to_string(),
            _ => String::new(),
        });
        wb.doc_mut().pivots.caches.push(cache);
        let mut t = PivotTable::create("PivotTable1", 0, 3);
        t.set_orient(0, Orient::Row);
        t.set_orient(1, Orient::Column);
        t.fields[2].orient = Orient::Data;
        t.add_data(DataField {
            src: 2,
            caption: "Sum of N".into(),
            func: Func::Sum,
            numfmt: Some("General".into()),
            show: Default::default(),
        });
        wb.pivot_add(t, PivotLayout::at(s, 0, 0));
        pivot_update(&mut wb, 0).unwrap();

        assert_eq!(name(&wb, 0, "x"), err(XlError::NA));

        assert_eq!(name(&wb, 0, "A[x]"), num(1.0));
        assert_eq!(name(&wb, 0, "A[x] B[y]"), num(1.0));

        assert_eq!(name(&wb, 0, "A x"), err(XlError::NA));

        assert_eq!(name(&wb, 0, "B"), err(XlError::REF));
    }

    #[test]
    fn name_syntax_field_off_the_axes_selects_nothing() {
        let (mut wb, ti) = fixture(false);

        wb.doc_mut().pivots.tables[ti].set_orient(1, Orient::Hidden);
        pivot_update(&mut wb, ti).unwrap();
        assert_eq!(name(&wb, ti, "East"), num(30.0));
        assert_eq!(name(&wb, ti, "Product[Plum]"), err(XlError::REF));
        assert_eq!(name(&wb, ti, "East Plum"), err(XlError::REF));
    }
}
