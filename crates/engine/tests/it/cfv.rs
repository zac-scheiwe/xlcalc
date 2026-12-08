use xlcalc::{parse_cell_ref, Workbook};
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::Value;
use xlcalc_model::cfv::{CfKind, CfRule, Dxf};

fn setup() -> (Workbook, xlcalc_core::address::SheetId) {
    let mut wb = Workbook::new();
    let s = wb.model().sheet_at(0).id;
    for r in 0..6u32 {
        wb.set_value(CellAddr::new(s, r, 0), Value::Number(f64::from(r + 1)));
        wb.set_value(CellAddr::new(s, r, 1), Value::Number(f64::from(6 - r)));
    }
    (wb, s)
}

fn rule(wb: &mut Workbook, s: xlcalc_core::address::SheetId, kind: CfKind, f1: &str) {
    let anchor = parse_cell_ref(wb, "A1", s).unwrap();
    let f1 = {
        let b = wb.book();
        let hd = b.calc.host_display();
        b.model
            .cfv_to_relative(
                f1,
                anchor,
                b.compile_env(),
                hd.as_ref().map(|f| f as &dyn Fn(&str) -> Option<String>),
            )
            .unwrap()
    };
    let rule = CfRule {
        id: 0,
        kind,
        prio: 0,
        stop: true,
        f1: Some(f1),
        f2: None,
        dxf: Dxf::default(),
    };
    wb.doc_mut()
        .cfv_sheet_mut(s)
        .add_rule(rule, vec![Rect::new(0, 0, 5, 1)]);
}

#[test]
fn expression_rule_holds_per_cell() {
    let (mut wb, s) = setup();
    rule(&mut wb, s, CfKind::Expression, "=$A1>$B1");
    let holds = |wb: &Workbook, r| wb.book().cf_holds(s, 0, r, 0);
    assert!(!holds(&wb, 0));
    assert!(!holds(&wb, 2));
    assert!(holds(&wb, 3));
    assert!(holds(&wb, 5));
}
