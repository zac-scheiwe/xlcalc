use xlcalc::edit::sort::sort_range;
use xlcalc::edit::{sort::SortKey, sort::SortSpec};
use xlcalc::Workbook;
use xlcalc_calc::calc_notes::Notice;
use xlcalc_commands::fillseries::data_series;
use xlcalc_commands::replace::replace_range;
use xlcalc_commands::{fillseries::SeriesSpec, replace::ReplaceSpec};
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;

fn at(s: SheetId, r: u32, c: u32) -> CellAddr {
    CellAddr::new(s, r, c)
}

fn rect(r0: u32, c0: u32, r1: u32, c1: u32) -> Rect {
    Rect::new(r0, c0, r1, c1)
}

fn changed(sheet: SheetId, areas: &[Rect]) -> Notice {
    Notice::Changed {
        sheet,
        areas: areas.to_vec(),
    }
}

fn calculated(sheets: &[SheetId]) -> Notice {
    Notice::Calculated {
        sheets: sheets.to_vec(),
    }
}

fn no_change(n: &[Notice]) -> bool {
    !n.iter().any(|n| matches!(n, Notice::Changed { .. }))
}

fn book() -> (Workbook, SheetId) {
    let mut wb = Workbook::new();
    let s = wb.model().sheet_at(0).id;
    for r in 0..6 {
        wb.set_value(at(s, r, 0), Value::Number(f64::from(r + 1)));
    }
    wb.set_formula(at(s, 0, 1), "=SUM(A1:A6)").unwrap();
    wb.take_notices();
    (wb, s)
}

#[test]
fn data_series_gives_one_change_for_the_cells_it_wrote() {
    let (mut wb, s) = book();
    wb.set_value(at(s, 0, 15), Value::Number(1.0));
    wb.take_notices();
    let spec = SeriesSpec {
        rows: Some(false),
        ..Default::default()
    };
    data_series(&mut wb, s, rect(0, 15, 4, 15), &spec).unwrap();

    assert_eq!(
        wb.take_notices(),
        [changed(s, &[rect(1, 15, 4, 15)]), Notice::AfterCalculate]
    );
}

#[test]
fn replace_gives_the_cells_it_changed() {
    let (mut wb, s) = book();
    let spec = ReplaceSpec {
        what: "6".into(),
        with: "8".into(),
        ..Default::default()
    };
    replace_range(&mut wb, s, rect(0, 0, 7, 0), &spec).unwrap();
    assert_eq!(
        wb.take_notices(),
        [
            changed(s, &[rect(5, 0, 5, 0)]),
            calculated(&[s]),
            Notice::AfterCalculate
        ]
    );
}

#[test]
fn sort_gives_no_change() {
    let (mut wb, s) = book();
    let spec = SortSpec {
        keys: vec![SortKey {
            index: 0,
            descending: true,
            color: None,
        }],
        ..Default::default()
    };
    sort_range(&mut wb, s, rect(0, 0, 5, 0), &spec).unwrap();
    let n = wb.take_notices();
    assert!(no_change(&n) && n.last() == Some(&Notice::AfterCalculate));
}
