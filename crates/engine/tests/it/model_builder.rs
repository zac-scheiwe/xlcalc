use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::{CalcMode, SheetKind, SheetState};
use xlcalc_model::{workbook::Model, FormulaKind, ModelBuilder, NameSpec, TableSpec};

fn at(s: SheetId, r: u32, c: u32) -> CellAddr {
    CellAddr::new(s, r, c)
}

const FORMULAS: [(u32, u32, u32, &str); 6] = [
    (0, 0, 4, "SUM(Sales[Qty])"),
    (0, 1, 4, "Rate*2+Sheet1!A2"),
    (0, 2, 4, "IF(B2>1,\"yes\",\"no\")"),
    (1, 0, 0, "Sheet1!A2+Sheet1!A3"),
    (0, 3, 5, "SUM(A2:A3)"),
    (0, 4, 5, "TOTAL()+1"),
];

fn via_commands() -> Workbook {
    let mut wb = Workbook::empty();
    wb.set_mode(CalcMode::Manual);
    let s1 = wb.add_sheet("Sheet1").unwrap();
    let s2 = wb.add_sheet("Other").unwrap();
    let ids = [s1, s2];
    wb.set_value(at(s1, 0, 0), Value::from("Qty"));
    wb.set_value(at(s1, 0, 1), Value::from("Price"));
    wb.set_value(at(s1, 1, 0), Value::Number(1.0));
    wb.set_value(at(s1, 2, 0), Value::Number(2.0));
    wb.set_value(at(s1, 1, 1), Value::Number(10.0));
    wb.add_table("Sales", s1, Rect::new(0, 0, 2, 1)).unwrap();
    wb.define_name("Rate", "=Sheet1!$B$2", None).unwrap();
    wb.define_name("Local", "=Sheet1!$A$3", Some(s1)).unwrap();
    for (sheet, r, c, t) in FORMULAS {
        wb.set_legacy_input_cached(at(ids[sheet as usize], r, c), &format!("={t}"))
            .ok();
    }
    wb
}

fn via_builder() -> Model {
    let mut b = ModelBuilder::new();
    let s1 = b
        .sheet("Sheet1", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    let s2 = b
        .sheet("Other", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    let ids = [s1, s2];
    b.constant(at(s1, 1, 0), Value::Number(1.0)).unwrap();
    b.constant(at(s1, 2, 0), Value::Number(2.0)).unwrap();
    b.constant(at(s1, 1, 1), Value::Number(10.0)).unwrap();

    for (sheet, r, c, t) in FORMULAS {
        b.formula(at(ids[sheet as usize], r, c), t, FormulaKind::Plain, None)
            .unwrap();
    }
    b.name(NameSpec::new("Rate", "=Sheet1!$B$2", None));
    b.name(NameSpec::new("Local", "=Sheet1!$A$3", Some(s1)));
    b.table(TableSpec {
        name: "Sales".into(),
        sheet: s1,
        rect: Rect::new(0, 0, 2, 1),
        headers: true,
        totals: false,
        columns: vec!["Qty".into(), "Price".into()],
        style: None,
        filter: None,
    })
    .unwrap();
    let built = b.finish();
    assert!(built.refused.is_empty(), "{:?}", built.refused);
    built.model
}

fn picture(m: &Model) -> String {
    use std::fmt::Write;
    let mut out = String::new();
    for sh in m.sheets() {
        writeln!(out, "sheet {} {:?} {:?}", sh.name, sh.kind, sh.state).unwrap();
        for (r, c, e) in sh.entries() {
            match e {
                xlcalc_model::workbook::Entry::Const(v) => {
                    writeln!(out, "  {r},{c} const {v:?}").unwrap()
                }
                xlcalc_model::workbook::Entry::Formula(f) => {
                    let text = m.formula_text(*f, None);
                    writeln!(out, "  {r},{c} = {} born {}", text, m.cold(*f).born).unwrap()
                }
            }
        }
    }
    let mut names: Vec<_> = m
        .names
        .iter()
        .map(|d| format!("name {} {:?} {}", d.name, d.scope, d.refers_to))
        .collect();
    names.sort();
    for n in names {
        writeln!(out, "{n}").unwrap();
    }
    for t in &m.tables {
        writeln!(
            out,
            "table {} {} {:?} {:?} {:?} headers {} totals {} style {:?} {:?}",
            t.name, t.disp, t.sheet, t.rect, t.columns, t.headers, t.totals, t.style, t.stripes
        )
        .unwrap();
    }
    out
}

#[test]
fn a_small_workbook_built_by_the_builder_equals_the_command_built_one() {
    let wb = via_commands();
    let m = via_builder();
    let (a, b) = (picture(wb.model()), picture(&m));
    assert_eq!(a, b, "commands:\n{a}\nbuilder:\n{b}");
    assert!(a.contains("born 6"), "{a}");
}

#[test]
fn born_follows_the_insert_order_not_the_address_order() {
    let m = via_builder();
    let mut by_born: Vec<_> = m
        .formula_ids()
        .map(|f| (m.cold(f).born, m.formula(f).addr))
        .collect();
    by_born.sort_by_key(|x| x.0);
    let want: Vec<_> = FORMULAS
        .iter()
        .map(|&(s, r, c, _)| at(SheetId(s + 1), r, c))
        .collect();
    assert_eq!(by_born.iter().map(|x| x.1).collect::<Vec<_>>(), want);
}

use xlcalc_model::{Built, LoadPlan};

const CACHED: [f64; 6] = [99.0, 98.0, 97.0, 96.0, 95.0, 94.0];

fn built(plan: LoadPlan, cached: bool) -> Built {
    let mut b = ModelBuilder::new();
    let s1 = b
        .sheet("Sheet1", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    let s2 = b
        .sheet("Other", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    let ids = [s1, s2];
    b.constant(at(s1, 0, 0), Value::from("Qty")).unwrap();
    b.constant(at(s1, 0, 1), Value::from("Price")).unwrap();
    b.constant(at(s1, 1, 0), Value::Number(1.0)).unwrap();
    b.constant(at(s1, 2, 0), Value::Number(2.0)).unwrap();
    b.constant(at(s1, 1, 1), Value::Number(10.0)).unwrap();
    b.table(TableSpec {
        name: "Sales".into(),
        sheet: s1,
        rect: Rect::new(0, 0, 2, 1),
        headers: true,
        totals: false,
        columns: vec!["Qty".into(), "Price".into()],
        style: None,
        filter: None,
    })
    .unwrap();
    b.name(NameSpec::new("Rate", "=Sheet1!$B$2", None));
    b.name(NameSpec::new("Local", "=Sheet1!$A$3", Some(s1)));
    for (i, (sheet, r, c, t)) in FORMULAS.iter().enumerate() {
        let v = cached.then(|| Value::Number(CACHED[i]));
        b.formula(at(ids[*sheet as usize], *r, *c), t, FormulaKind::Plain, v)
            .unwrap();
    }
    *b.plan_mut() = plan;
    b.finish()
}

fn by_commands(plan: &LoadPlan, cached: bool) -> Workbook {
    let mut wb = via_commands();
    let ids: Vec<SheetId> = wb.model().sheets().map(|s| s.id).collect();
    let mut saved = Vec::new();
    if cached {
        for (i, (sheet, r, c, _)) in FORMULAS.iter().enumerate() {
            let a = at(ids[*sheet as usize], *r, *c);
            wb.seed_value(a, Value::Number(CACHED[i]));
            saved.push((a, Value::Number(CACHED[i])));
        }
    }
    wb.full_recalc();
    if plan.manual {
        for (a, v) in saved {
            wb.restore_saved_value(a, v);
        }
        if !plan.kept {
            wb.set_load_pending(plan.calc_id);
        }
    } else {
        wb.set_mode(CalcMode::Automatic);
        if plan.kept {
            wb.open_like_excel(&saved, &[], &[]);
        }
    }
    wb
}

fn num(wb: &Workbook, a: CellAddr) -> f64 {
    match wb.model().value(a) {
        Value::Number(n) => n,
        v => panic!("{v:?}"),
    }
}

fn first_calc_picture(wb: &mut Workbook) -> String {
    use std::fmt::Write;
    let mut out = picture(wb.model());
    let ids: Vec<_> = wb.model().formula_ids().collect();
    for f in ids {
        let c = wb.model().formula(f);
        let ch = wb.model().hot(f);
        writeln!(
            out,
            "{:?} value {:?} seq {} dirty {}",
            c.addr, c.value, ch.seq, ch.dirty
        )
        .unwrap();
    }
    writeln!(
        out,
        "mode {:?} pending {:?}",
        wb.model().settings.mode,
        wb.book().load_pending()
    )
    .unwrap();
    writeln!(out, "{}", wb.debug_chain_keys()).unwrap();
    out
}

fn same_as_commands(plan: LoadPlan, cached: bool) {
    let mut a = by_commands(&plan, cached);
    let loaded = Workbook::from_model(built(plan, cached));
    assert!(loaded.refused.is_empty() && loaded.refused_names.is_empty());
    let mut b = loaded.workbook;
    let (x, y) = (first_calc_picture(&mut a), first_calc_picture(&mut b));
    assert_eq!(
        x, y,
        "commands:
{x}
from_model:
{y}"
    );
}

#[test]
fn from_model_automatic_full_calculation_equals_the_commands() {
    same_as_commands(LoadPlan::default(), false);
    same_as_commands(LoadPlan::default(), true);
}

#[test]
fn from_model_manual_mode_keeps_the_stale_results_and_holds_pending() {
    let plan = LoadPlan {
        manual: true,
        kept: false,
        calc_id: 191029,
        ..Default::default()
    };
    same_as_commands(plan.clone(), true);
    let wb = Workbook::from_model(built(plan, true)).workbook;
    assert_eq!(wb.book().load_pending(), Some(191029));
    assert_eq!(wb.model().settings.mode, CalcMode::Manual);
    assert_eq!(num(&wb, at(SheetId(1), 1, 4)), 98.0);
    let kept = LoadPlan {
        manual: true,
        kept: true,
        ..Default::default()
    };
    same_as_commands(kept.clone(), true);
    assert_eq!(
        Workbook::from_model(built(kept, true))
            .workbook
            .book()
            .load_pending(),
        None
    );
}

#[test]
fn from_model_open_like_excel_keeps_stored_results_of_non_volatile_formulas() {
    let plan = LoadPlan {
        kept: true,
        ..Default::default()
    };
    same_as_commands(plan.clone(), true);
    let loaded = Workbook::from_model(built(plan, true));
    assert!(loaded.opened_uncalculated);

    let mut wb = loaded.workbook;
    assert_eq!(num(&wb, at(SheetId(1), 0, 4)), 99.0);
    wb.full_recalc();
    assert_eq!(num(&wb, at(SheetId(1), 0, 4)), 3.0);
}

const MIXED: [(u32, u32, &str); 4] = [
    (0, 1, "D1*10"),
    (5, 0, "CONCAT(A2,\"x\")"),
    (5, 1, "SUM(A2:A4)+B2"),
    (6, 0, "XLOOKUP(2,A2:A4,B2:B4)"),
];

fn mixed_commands() -> Workbook {
    let mut wb = Workbook::empty();
    wb.set_mode(CalcMode::Manual);
    let s = wb.add_sheet("Sheet1").unwrap();
    for (r, v) in [(1, 1.0), (2, 2.0), (3, 3.0)] {
        wb.set_value(at(s, r, 0), Value::Number(v));
    }
    wb.set_value(at(s, 0, 3), Value::Number(2.0));
    for (r, c, t) in MIXED {
        wb.set_legacy_input_cached(at(s, r, c), &format!("={t}"))
            .ok();
    }
    wb.load_data_table(
        s,
        Rect::new(0, 0, 3, 1),
        None,
        Some(xlcalc_model::datatable::TableInput::Cell(at(s, 0, 3))),
    )
    .unwrap();
    wb.full_recalc();
    wb.set_mode(CalcMode::Automatic);
    wb
}

fn mixed_built() -> Built {
    let mut b = ModelBuilder::new();
    let s = b
        .sheet("Sheet1", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    for (r, v) in [(1, 1.0), (2, 2.0), (3, 3.0)] {
        b.constant(at(s, r, 0), Value::Number(v)).unwrap();
    }
    b.constant(at(s, 0, 3), Value::Number(2.0)).unwrap();
    for (r, c, t) in MIXED {
        b.formula(at(s, r, c), t, FormulaKind::Plain, None).unwrap();
    }
    b.data_table(xlcalc_model::DataTableSpec {
        sheet: s,
        rect: Rect::new(0, 0, 3, 1),
        row_input: None,
        col_input: Some(xlcalc_model::datatable::TableInput::Cell(at(s, 0, 3))),
    });
    b.finish()
}

#[test]
fn from_model_makes_data_tables_and_notes_hidden_names_like_the_commands() {
    let mut a = mixed_commands();
    let loaded = Workbook::from_model(mixed_built());
    assert!(loaded.refused.is_empty() && loaded.refused_data_tables.is_empty());
    let mut b = loaded.workbook;
    let hidden = |wb: &Workbook| {
        let mut h: Vec<String> = wb.model().names.hidden().map(str::to_string).collect();
        h.sort();
        h
    };
    assert_eq!(hidden(&a), hidden(&b));
    assert!(
        hidden(&b).iter().any(|n| n.starts_with("_xlfn.")),
        "{:?}",
        hidden(&b)
    );

    let value = |wb: &Workbook, r, c| format!("{:?}", wb.model().value(at(SheetId(1), r, c)));
    for r in 0..8 {
        for c in 0..4 {
            assert_eq!(value(&a, r, c), value(&b, r, c), "{r},{c}");
        }
    }
    assert_eq!(num(&b, at(SheetId(1), 2, 1)), 20.0);
    assert_eq!(
        first_calc_picture(&mut a)
            .lines()
            .filter(|l| l.contains("value"))
            .count(),
        first_calc_picture(&mut b)
            .lines()
            .filter(|l| l.contains("value"))
            .count()
    );
}

#[test]
fn from_model_installs_the_sheet_autofilter() {
    use xlcalc_model::view::filterfile::RangeFilterFile;
    let mut b = ModelBuilder::new();
    let s = b
        .sheet("Sheet1", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    for r in 0..4 {
        b.constant(at(s, r, 0), Value::Number(r as f64)).unwrap();
    }
    b.range_filter(
        s,
        RangeFilterFile {
            rect: Rect::new(0, 0, 3, 0),
            columns: Vec::new(),
            sort: None,
        },
    );
    b.filter_mode(s);
    let loaded = Workbook::from_model(b.finish());
    assert!(loaded.unfiltered.is_empty());
    assert!(loaded.workbook.model().filter_mode(s));
}
