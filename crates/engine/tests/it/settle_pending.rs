use xlcalc::Workbook;
use xlcalc_calc::workbook::{RetryWhy, Settle};
use xlcalc_core::address::CellAddr;

fn settle(wb: &Workbook, at: CellAddr) -> Settle {
    let book = wb.book();
    let fid = book.model.formula_at(at).expect("a formula");
    book.calc.settle(book.model, fid)
}

#[test]
fn blocked_spill_source_is_retry_spill_then_clean() {
    let mut wb = Workbook::new();
    let s = wb.model().sheet_at(0).id;
    let (a2, c2, d2) = (
        CellAddr::new(s, 1, 0),
        CellAddr::new(s, 1, 2),
        CellAddr::new(s, 1, 3),
    );
    wb.set_input(a2, "=A2+0").unwrap();
    wb.set_input(c2, "=LET(x,{\"a\",1},y,x+1,x*y)").unwrap();
    wb.check_invariants().unwrap();
    wb.set_input(d2, "13").unwrap();
    wb.check_invariants().unwrap();
    assert_eq!(settle(&wb, c2), Settle::Retry(RetryWhy::Spill));
    wb.clear(d2);
    wb.check_invariants().unwrap();
    assert_eq!(settle(&wb, c2), Settle::Clean);
}
