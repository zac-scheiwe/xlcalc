use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::CalcMode;

const FORMULAS: [&str; 6] = [
    "=Rate",
    "=SUM(Rate)+1",
    "=Rate+0",
    "=IF(Rate>1,1,2)",
    "=ROWS(Rate)",
    "=INDEX(Rate,2)",
];

fn a(s: SheetId, r: u32, c: u32) -> CellAddr {
    CellAddr::new(s, r, c)
}

fn base() -> (Workbook, SheetId) {
    let mut wb = Workbook::new();
    let s = wb.model().sheet_at(0).id;
    wb.set_mode(CalcMode::Manual);
    for r in 0..4u32 {
        wb.set_value(a(s, r, 0), Value::Number(f64::from(r + 1)));
    }
    (wb, s)
}

fn enter_all(wb: &mut Workbook, s: SheetId) -> Vec<String> {
    let mut out = Vec::new();
    for (i, f) in FORMULAS.iter().enumerate() {
        let col = 3 + 2 * i as u32;
        let r = wb.set_formula(a(s, 0, col), f);
        wb.full_recalc();
        out.push(format!(
            "{f}: {:?} | {:?} | {:?} | {:?}",
            r.is_ok(),
            wb.book().value(a(s, 0, col)),
            wb.book().value(a(s, 1, col)),
            wb.book().formula_text(a(s, 0, col))
        ));
    }
    out
}

fn hidden(wb: &Workbook) -> Vec<String> {
    let mut v: Vec<String> = wb.model().names().hidden().map(str::to_string).collect();
    v.sort();
    v
}

#[test]
fn name_redefined_between_entries() {
    let (mut wb, s) = base();
    wb.define_name("Rate", "=Sheet1!$A$1:$A$4", None).unwrap();
    let first = enter_all(&mut wb, s);
    assert!(first.iter().any(|x| x.contains("Number(2.0)")), "{first:?}");
    wb.define_name("Rate", "=Sheet1!$A$1", None).unwrap();
    let got = enter_all(&mut wb, s);
    let (mut fresh, fs) = base();
    fresh.define_name("Rate", "=Sheet1!$A$1", None).unwrap();
    assert_eq!(got, enter_all(&mut fresh, fs));
    assert_ne!(got, first);
}

#[test]
fn name_deleted_between_entries() {
    let (mut wb, s) = base();
    wb.define_name("Rate", "=Sheet1!$A$1:$A$4", None).unwrap();
    enter_all(&mut wb, s);
    wb.delete_name("Rate", None);
    let got = enter_all(&mut wb, s);
    let (mut fresh, fs) = base();
    assert_eq!(got, enter_all(&mut fresh, fs));
}

#[test]
fn name_renamed_between_entries() {
    let (mut wb, s) = base();
    wb.define_name("Rate", "=Sheet1!$A$1:$A$4", None).unwrap();
    enter_all(&mut wb, s);
    wb.rename_name("Rate", None, "Other").unwrap();
    let got = enter_all(&mut wb, s);

    let (mut fresh, fs) = base();
    fresh
        .define_name("Other", "=Sheet1!$A$1:$A$4", None)
        .unwrap();
    assert_eq!(got, enter_all(&mut fresh, fs));
    wb.rename_name("Other", None, "Rate").unwrap();
    let back = enter_all(&mut wb, s);
    let (mut fresh, fs) = base();
    fresh
        .define_name("Rate", "=Sheet1!$A$1:$A$4", None)
        .unwrap();
    assert_eq!(back, enter_all(&mut fresh, fs));
}

#[test]
fn sheet_scoped_name_follows_sheet_rename_and_delete() {
    let (mut wb, s) = base();
    let s2 = wb.add_sheet("Two").unwrap();
    for r in 0..4u32 {
        wb.set_value(a(s2, r, 0), Value::Number(10.0 * f64::from(r + 1)));
    }
    wb.define_name("Rate", "=Sheet1!$A$1", None).unwrap();
    wb.define_name("Rate", "=Two!$A$1:$A$4", Some(s2)).unwrap();

    let on_two = enter_all(&mut wb, s2);
    let on_one = enter_all(&mut wb, s);
    assert_ne!(on_two, on_one);
    wb.rename_sheet(s2, "Renamed").unwrap();
    assert_eq!(enter_all(&mut wb, s2), on_two);
    assert_eq!(enter_all(&mut wb, s), on_one);
    wb.delete_sheet(s2).unwrap();
    let got = enter_all(&mut wb, s);
    let (mut fresh, fs) = base();
    fresh.define_name("Rate", "=Sheet1!$A$1", None).unwrap();
    assert_eq!(got, enter_all(&mut fresh, fs));
}

#[test]
fn hidden_names_follow_the_formula_text() {
    let (mut wb, s) = base();
    wb.define_name("Rate", "=Sheet1!$A$1:$A$4", None).unwrap();
    wb.set_formula(a(s, 0, 3), "=SUM(Rate)").unwrap();
    wb.set_formula(a(s, 0, 4), "=MAX(A1:A4)").unwrap();
    assert!(hidden(&wb).is_empty(), "{:?}", hidden(&wb));
    wb.set_formula(a(s, 0, 5), "=XLOOKUP(2,A1:A4,A1:A4)")
        .unwrap();
    wb.set_formula(a(s, 0, 6), "=@Rate").unwrap();
    wb.set_formula(a(s, 0, 7), "=LET(x,1,x+Rate)").unwrap();
    let got = hidden(&wb);
    let (mut fresh, fs) = base();
    fresh
        .define_name("Rate", "=Sheet1!$A$1:$A$4", None)
        .unwrap();
    fresh
        .set_formula(a(fs, 0, 5), "=XLOOKUP(2,A1:A4,A1:A4)")
        .unwrap();
    fresh.set_formula(a(fs, 0, 6), "=@Rate").unwrap();
    fresh.set_formula(a(fs, 0, 7), "=LET(x,1,x+Rate)").unwrap();
    assert_eq!(got, hidden(&fresh));
    assert!(got.iter().any(|n| n.contains("xlfn.XLOOKUP")), "{got:?}");
    assert!(got.iter().any(|n| n.contains("xlfn.SINGLE")), "{got:?}");
    assert!(got.iter().any(|n| n.contains("xlpm.x")), "{got:?}");
}
