use xlcalc::Workbook;
use xlcalc_calc::workbook::ScratchBook;
use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;

const TEXTS: &[&str] = &[
    "1+2",
    "3*4-5",
    "10/4",
    "10/0",
    "2^10",
    "2^0.5",
    "-3+1",
    "(1+2)*(3+4)",
    "1.5E+300*1E+10",
    "0.1+0.2",
    "0.1+0.2-0.3",
    "1/3",
    "100*(1-0.075)",
    "5%",
    "50%*200",
    "7/7",
    "1E-320/10",
    "123456789012345.678+0.5",
    "IF(2>1,10,20)",
    "IF(0,1,2)",
    "SQRT(2)",
    "SQRT(-1)",
    "ABS(-2.5)+MAX(1,2,3)",
    "ROUND(2.675,2)",
    "SUM(1,2,3)/COUNT(1,2,3)",
    "#N/A",
    "#DIV/0!+1",
    "1+\"a\"",
    "\"abc\"",
    "TRUE+1",
    "1=1",
    "LN(0)",
    "EXP(1)",
    "MOD(10,3)*PI()",
    "ROW()+COLUMN()",
    "foo+1",
    "1+",
    "9.99999999999999E+307*10",
    "1-0.9",
];

fn bits(v: &Value) -> String {
    match v {
        Value::Number(n) => format!("n{:016x}", n.to_bits()),
        other => format!("{other:?}"),
    }
}

#[test]
fn scratch_book_evaluates_bitwise_like_a_workbook() {
    let wb = Workbook::new();
    let scratch = ScratchBook::new();
    let a = CellAddr::new(wb.book().model.active_sheet(), 0, 0);
    assert_eq!(a, CellAddr::new(scratch.model.active_sheet(), 0, 0));
    assert!(TEXTS.len() >= 30);
    for t in TEXTS {
        let w = wb.book().cfv_eval(t, a, a);
        let s = scratch.book().cfv_eval(t, a, a);
        assert_eq!(bits(&w), bits(&s), "{t}");
    }
}

#[test]
fn scratch_book_has_the_state_of_a_new_workbook() {
    let wb = Workbook::new();
    let s = ScratchBook::new();
    assert_eq!(wb.book().model.next_sheet, s.model.next_sheet);
    assert_eq!(wb.book().model.sheets.len(), s.model.sheets.len());
    assert_eq!(wb.book().model.sheets[0].name, s.model.sheets[0].name);
    assert_eq!(wb.book().model.session.active, s.model.session.active);
    assert_eq!(wb.book().calc.state.dead_pending, s.calc.state.dead_pending);
}
