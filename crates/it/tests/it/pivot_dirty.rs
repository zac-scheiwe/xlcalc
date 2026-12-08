use xlcalc::Workbook;
use xlcalc_calc::workbook::Settle;
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::Value;
use xlcalc_model::workbook::pivot_data::{
    DataField, Func, Orient, PivotCache, PivotLayout, PivotTable,
};
use xlcalc_model::workbook::CalcMode;

const SUM_AT: (u32, u32) = (0, 0);

fn build(mode: CalcMode) -> (Workbook, CellAddr) {
    let mut wb = Workbook::new();
    let s = wb.model().sheet_at(0).id;
    let rows = [
        ("Region", "Qtr", 0.0),
        ("East", "Q1", 10.0),
        ("West", "Q1", 20.0),
        ("East", "Q2", 5.0),
        ("West", "Q2", 7.0),
    ];
    for (r, row) in rows.iter().enumerate() {
        let r = r as u32;
        wb.set_value(CellAddr::new(s, r, 0), Value::text(row.0));
        wb.set_value(CellAddr::new(s, r, 1), Value::text(row.1));
        wb.set_value(
            CellAddr::new(s, r, 2),
            if r == 0 {
                Value::text("Amount")
            } else {
                Value::Number(row.2)
            },
        );
    }
    let cache = PivotCache::read(wb.model(), "Sheet1!R1C1:R5C3", s, Rect::new(0, 0, 4, 2)).unwrap();
    wb.doc_mut().pivots.caches.push(cache);
    let mut t = PivotTable::create("PT1", 0, 3);
    t.set_orient(0, Orient::Row);
    t.set_orient(1, Orient::Column);
    t.data.push(DataField {
        src: 2,
        caption: "Sum of Amount".into(),
        func: Func::Sum,
        numfmt: None,
        show: Default::default(),
    });
    wb.pivot_add(t, PivotLayout::at(s, 2, 4));
    xlcalc_commands::pivot::pivot_update(&mut wb, 0).unwrap();
    let body = wb.doc().pivots.tables[0]
        .ranges
        .data_body
        .expect("a data body");
    let s2 = wb.add_sheet("Sheet2").unwrap();
    let at = CellAddr::new(s2, SUM_AT.0, SUM_AT.1);
    let text = format!(
        "=SUM(Sheet1!{}:{})",
        CellAddr::new(s, body.r0, body.c0).a1(),
        CellAddr::new(s, body.r1, body.c1).a1()
    );
    wb.set_input(at, &text).unwrap();
    wb.set_mode(mode);
    (wb, at)
}

fn refresh(wb: &mut Workbook) {
    let s = wb.model().sheet_at(0).id;
    wb.set_value(CellAddr::new(s, 1, 2), Value::Number(110.0));
    let cache = PivotCache::read(wb.model(), "Sheet1!R1C1:R5C3", s, Rect::new(0, 0, 4, 2)).unwrap();
    wb.doc_mut().pivots.caches[0] = cache;
    xlcalc_commands::pivot::pivot_update(wb, 0).unwrap();
}

fn state(wb: &Workbook, at: CellAddr) -> Settle {
    let book = wb.book();
    let fid = book.model.formula_at(at).expect("a formula");
    book.calc.settle(book.model, fid)
}

#[test]
fn manual_refresh_leaves_the_reader_pending_until_calculate() {
    let (mut wb, at) = build(CalcMode::Manual);
    wb.calculate();
    let before = wb.book().value(at);
    assert!(before.same_as(&Value::Number(168.0)), "{:?}", before);
    refresh(&mut wb);
    assert_eq!(
        state(&wb, at),
        Settle::Pending,
        "the reader of the pivot body is dirty"
    );
    wb.calculate();
    assert_eq!(state(&wb, at), Settle::Clean);
    assert!(
        wb.book().value(at).same_as(&Value::Number(568.0)),
        "{:?}",
        wb.book().value(at)
    );
}

#[test]
fn automatic_refresh_updates_the_reader_at_once() {
    let (mut wb, at) = build(CalcMode::Automatic);
    assert!(
        wb.book().value(at).same_as(&Value::Number(168.0)),
        "{:?}",
        wb.book().value(at)
    );
    refresh(&mut wb);
    assert!(
        wb.book().value(at).same_as(&Value::Number(568.0)),
        "{:?}",
        wb.book().value(at)
    );
    assert_eq!(state(&wb, at), Settle::Clean);
    wb.check_invariants().unwrap();
}
