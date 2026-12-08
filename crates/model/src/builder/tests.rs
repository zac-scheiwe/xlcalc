use super::*;
use crate::cfv::Dv;
use crate::sparkline::SparkGroup;
use crate::view::ColWidth;
use crate::workbook::Selection;
use crate::workbook::{CalcMode, SheetKind, SheetState};
use std::sync::Arc;
use xlcalc_core::address::Rect;

macro_rules! veq {
    ($a:expr, $b:expr) => {
        assert_eq!(format!("{:?}", $a), format!("{:?}", $b))
    };
}

fn at(s: SheetId, r: u32, c: u32) -> CellAddr {
    CellAddr::new(s, r, c)
}

fn one_sheet() -> (ModelBuilder, SheetId) {
    let mut b = ModelBuilder::new();
    let s = b
        .sheet("Sheet1", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    (b, s)
}

fn text_of(m: &Model, a: CellAddr) -> String {
    let fid = m.formula_at(a).expect("a formula");
    m.formula_text(fid, None).into_owned()
}

#[test]
fn sheets_of_every_kind_in_tab_order() {
    let mut b = ModelBuilder::new();
    let kinds = [
        ("W", SheetKind::Worksheet, SheetState::Visible),
        ("C", SheetKind::Chart, SheetState::Hidden),
        ("M", SheetKind::Macro, SheetState::VeryHidden),
        ("I", SheetKind::MacroIntl, SheetState::Visible),
        ("D", SheetKind::Dialog, SheetState::Visible),
        ("O", SheetKind::Module, SheetState::Visible),
    ];
    for (n, k, st) in kinds {
        b.sheet(n, k, st).unwrap();
    }
    assert_eq!(
        b.sheet("w", SheetKind::Worksheet, SheetState::Visible),
        Err(EditError::DuplicateSheet("w".into()))
    );
    let built = b.finish();
    let m = &built.model;
    assert_eq!(m.sheet_count(), 6);
    for (i, (n, k, st)) in kinds.iter().enumerate() {
        let s = m.sheet_at(i);
        assert_eq!((s.name.as_str(), s.kind, s.state), (*n, *k, *st));
        assert_eq!(s.id, SheetId(i as u32 + 1));
    }
    assert!(!m.file_load, "the load is over");
}

#[test]
fn the_active_sheet_is_the_last_added_until_set() {
    let mut b = ModelBuilder::new();
    let a = b
        .sheet("A", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    let h = b
        .sheet("H", SheetKind::Worksheet, SheetState::Hidden)
        .unwrap();
    assert_eq!(b.model().active_sheet(), h);
    assert_eq!(b.set_active_sheet(h), Err(EditError::NoVisibleSheet));
    b.set_active_sheet(a).unwrap();
    assert_eq!(b.finish().model.active_sheet(), a);
}

#[test]
fn constants_and_apostrophes() {
    let (mut b, s) = one_sheet();
    b.constant(at(s, 0, 0), Value::Number(1.5)).unwrap();
    b.constant(at(s, 0, 1), Value::from("x")).unwrap();
    b.constant(at(s, 0, 2), Value::Blank).unwrap();
    b.constant(at(s, 1, 0), Value::Bool(true)).unwrap();
    b.constant(at(s, 1, 1), Value::from("5")).unwrap();
    b.apostrophe(at(s, 1, 1));
    assert_eq!(
        b.constant(at(SheetId(9), 0, 0), Value::Number(1.0)),
        Err(EditError::NoSuchSheet)
    );

    let max = xlcalc_core::address::MAX_ROWS;
    assert_eq!(
        b.constant(at(s, max, 0), Value::Number(1.0)),
        Err(EditError::OffGrid)
    );
    assert_eq!(
        b.formula(at(s, 0, u32::MAX), "1", FormulaKind::Plain, None),
        Err(EditError::OffGrid)
    );
    let t = b
        .sheet("T", SheetKind::Worksheet, SheetState::Visible)
        .unwrap();
    assert_eq!(
        b.constants(
            t,
            [(0, 0, Value::Number(2.0)), (max, 0, Value::Number(3.0))]
        ),
        Err(EditError::OffGrid)
    );
    let m = b.finish().model;
    veq!(m.value(at(t, 0, 0)), Value::Number(2.0));
    veq!(m.value(at(s, 0, 0)), Value::Number(1.5));
    veq!(m.value(at(s, 0, 1)), Value::from("x"));
    veq!(m.value(at(s, 0, 2)), Value::Blank);
    assert!(!m.has_own_entry(at(s, 0, 2)));
    veq!(m.value(at(s, 1, 0)), Value::Bool(true));
    assert!(m.apostrophe.contains_key(&at(s, 1, 1)));
}

#[test]
fn formulas_compile_in_insert_order_with_born_and_cached_values() {
    let (mut b, s) = one_sheet();
    b.constant(at(s, 0, 0), Value::Number(2.0)).unwrap();

    b.formula(
        at(s, 2, 0),
        "A1*3",
        FormulaKind::Plain,
        Some(Value::Number(6.0)),
    )
    .unwrap();
    b.formula(at(s, 1, 0), "a1+1", FormulaKind::Plain, None)
        .unwrap();
    b.formula(
        at(s, 1, 1),
        "SUM(A1:A3)",
        FormulaKind::Dynamic,
        Some(Value::Number(9.0)),
    )
    .unwrap();
    let built = b.finish();
    assert!(built.refused.is_empty());
    assert_eq!(built.next_born, 3);
    let m = &built.model;
    let born: Vec<(CellAddr, i64)> = m
        .formula_ids()
        .map(|f| (m.formula(f).addr, m.cold(f).born))
        .collect();
    assert_eq!(born, [(at(s, 2, 0), 1), (at(s, 1, 0), 2), (at(s, 1, 1), 3)]);

    assert_eq!(text_of(m, at(s, 1, 0)), "A1+1");
    assert_eq!(text_of(m, at(s, 1, 1)), "SUM(A1:A3)");
    veq!(m.value(at(s, 2, 0)), Value::Number(6.0));
    veq!(m.value(at(s, 1, 0)), Value::Number(0.0));
    veq!(m.value(at(s, 1, 1)), Value::Number(9.0));
    assert!(m.cold(m.formula_at(at(s, 1, 0)).unwrap()).legacy_entry);
    assert!(!m.cold(m.formula_at(at(s, 1, 1)).unwrap()).legacy_entry);
    assert_eq!(
        m.formula(m.formula_at(at(s, 1, 1)).unwrap())
            .formula
            .dynamic
            .get(),
        Some(true)
    );
}

#[test]
fn a_refused_formula_is_reported_and_leaves_no_cell() {
    let (mut b, s) = one_sheet();
    b.formula(at(s, 0, 0), "1+", FormulaKind::Plain, None)
        .unwrap();
    b.formula(at(s, 1, 0), "1+1", FormulaKind::Plain, None)
        .unwrap();
    let built = b.finish();
    assert_eq!(built.refused.len(), 1);
    assert_eq!(built.refused[0].0, at(s, 0, 0));
    assert!(built.model.formula_at(at(s, 0, 0)).is_none());

    assert_eq!(
        built
            .model
            .cold(built.model.formula_at(at(s, 1, 0)).unwrap())
            .born,
        1
    );
}

#[test]
fn shared_members_take_the_masters_tree() {
    let (mut b, s) = one_sheet();
    b.formula(at(s, 0, 1), "A1*2", FormulaKind::Plain, None)
        .unwrap();
    for r in 1..4 {
        b.formula(
            at(s, r, 1),
            &format!("A{}*2", r + 1),
            FormulaKind::SharedMember {
                master: at(s, 0, 1),
            },
            None,
        )
        .unwrap();
    }
    let m = b.finish().model;
    let tree = |r| {
        m.formula(m.formula_at(at(s, r, 1)).unwrap())
            .formula
            .clone()
    };
    assert!(Arc::ptr_eq(&tree(0), &tree(1)));
    assert!(Arc::ptr_eq(&tree(0), &tree(3)));
    assert_eq!(text_of(&m, at(s, 3, 1)), "A4*2");
}

#[test]
fn shared_members_compile_their_text_when_the_tree_depends_on_the_cell() {
    let (mut b, s) = one_sheet();

    b.formula(at(s, 1, 1), "A1", FormulaKind::Plain, None)
        .unwrap();
    b.formula(
        at(s, 2, 1),
        "A2",
        FormulaKind::SharedMember {
            master: at(s, 1, 1),
        },
        None,
    )
    .unwrap();

    b.formula(at(s, 0, 3), "(", FormulaKind::Plain, None)
        .unwrap();
    b.formula(
        at(s, 1, 3),
        "B2",
        FormulaKind::SharedMember {
            master: at(s, 0, 3),
        },
        None,
    )
    .unwrap();
    let built = b.finish();
    assert_eq!(built.refused.len(), 1);
    assert_eq!(text_of(&built.model, at(s, 2, 1)), "A2");
    assert_eq!(text_of(&built.model, at(s, 1, 3)), "B2");
}

#[test]
fn array_blocks_claim_their_cells() {
    let (mut b, s) = one_sheet();
    let block = Rect::new(0, 2, 1, 3);
    b.formula(at(s, 0, 2), "A1:B2*2", FormulaKind::Array(block), None)
        .unwrap();
    let built = b.finish();
    let m = &built.model;
    let f = m.formula(m.formula_at(at(s, 0, 2)).unwrap());
    assert_eq!(f.array, Some((2, 2)));
    assert_eq!(f.spill, Some(block));
    assert!(m.arrays_seen);
    assert!(matches!(&f.value, Value::Array(a) if a.rows == 2 && a.cols == 2));
    assert_eq!(f.formula.dynamic.get(), Some(false));
    assert_eq!(built.plan.uncached_arrays, [at(s, 0, 2)]);
    assert_eq!(m.spill_anchor(at(s, 1, 3)), Some(at(s, 0, 2)));
}

#[test]
fn names_compile_before_any_formula_whatever_the_insert_order() {
    let (mut b, s) = one_sheet();
    b.formula(at(s, 0, 0), "Rate*2", FormulaKind::Plain, None)
        .unwrap();
    b.name(NameSpec::new("Rate", "=Sheet1!$B$1", None));
    b.name(NameSpec::new("Total", "=SUM(Rate,1)", None));
    b.name(NameSpec::new("loc", "=Sheet1!$C$1", Some(s)));
    let mut hid = NameSpec::new("hid", "=Sheet1!$D$1", None);
    hid.hidden = true;
    b.name(hid);
    b.name(NameSpec::new("bad name", "=1", None));
    let built = b.finish();
    let m = &built.model;
    assert_eq!(built.refused_names.len(), 1);
    assert_eq!(built.refused_names[0].0, "bad name");
    assert_eq!(m.names.get("RATE", None).unwrap().refers_to, "Sheet1!$B$1");
    assert_eq!(
        m.names.get("LOC", Some(s)).unwrap().refers_to,
        "Sheet1!$C$1"
    );
    assert!(!m.names.is_visible("HID", None));

    assert!(m.names.placeholder("RATE").is_none());
    assert_eq!(text_of(m, at(s, 0, 0)), "Rate*2");
}

#[test]
fn an_alias_stays_bound_to_the_workbook_name() {
    let (mut b, s) = one_sheet();
    b.name(NameSpec::new("X", "=Sheet1!$A$1", None));

    b.name(NameSpec::new("X", "=Sheet1!$B$1", Some(s)));
    b.name_alias("_calc_wb_X", "X");
    b.name(NameSpec::new("Plain", "=X", None));
    let m = b.finish().model;
    let bound = |n: &str| {
        let d = m.names.get(n, None).unwrap();
        let mut sheet = None;
        xlcalc_formula::formula::walk(&d.formula.root, &mut |node| {
            if let xlcalc_formula::formula::Node::Name { sheet: sh, .. } = node {
                sheet = Some(sh.clone());
            }
        });
        sheet.flatten()
    };

    assert!(bound("PLAIN").is_some());
    assert!(bound("_CALC_WB_X").is_none());
    assert_eq!(m.sheet_count(), 1);
}

#[test]
fn a_table_has_its_header_cells_and_formulas_may_name_it() {
    let (mut b, s) = one_sheet();
    b.constant(at(s, 1, 0), Value::Number(1.0)).unwrap();
    b.constant(at(s, 2, 0), Value::Number(2.0)).unwrap();
    b.formula(at(s, 0, 4), "SUM(Sales[Qty])", FormulaKind::Plain, None)
        .unwrap();
    b.table(TableSpec {
        name: "Sales".into(),
        sheet: s,
        rect: Rect::new(0, 0, 3, 1),
        headers: true,
        totals: true,
        columns: vec!["Qty".into(), "Price".into()],
        style: Some((Some("TableStyleLight9".into()), [false, true, true, false])),
        filter: None,
    })
    .unwrap();
    let built = b.finish();
    assert!(built.refused.is_empty(), "{:?}", built.refused);
    let m = &built.model;
    veq!(m.value(at(s, 0, 0)), Value::from("Qty"));
    veq!(m.value(at(s, 0, 1)), Value::from("Price"));
    let t = m.table_by_name("sales").unwrap();
    assert_eq!(t.rect, Rect::new(0, 0, 3, 1));
    assert!(t.headers && t.totals);
    assert_eq!(t.columns, ["Qty", "Price"]);
    assert_eq!(t.style.as_deref(), Some("TableStyleLight9"));
    assert_eq!(t.stripes, [false, true, true, false]);
    assert!(!t.show_filter, "no autoFilter part: buttons off");
    assert_eq!(t.data_rows(), (1, 2));
    assert_eq!(text_of(m, at(s, 0, 4)), "SUM(Sales[Qty])");
}

#[test]
fn a_headerless_table_gets_no_cells() {
    let (mut b, s) = one_sheet();
    b.constant(at(s, 0, 0), Value::Number(1.0)).unwrap();
    b.table(TableSpec {
        name: "T".into(),
        sheet: s,
        rect: Rect::new(0, 0, 1, 0),
        headers: false,
        totals: false,
        columns: vec!["A".into()],
        style: None,
        filter: None,
    })
    .unwrap();
    let m = b.finish().model;
    let t = m.table_by_name("T").unwrap();
    assert!(!t.headers);
    assert_eq!(t.rect, Rect::new(0, 0, 1, 0));
    assert_eq!(t.columns, ["A"]);
    assert_eq!(m.sheet(s).unwrap().cell_count(), 1);
}

#[test]
fn tables_are_refused_when_they_overlap_or_repeat_a_name() {
    let (mut b, s) = one_sheet();
    let spec = |name: &str, rect| TableSpec {
        name: name.into(),
        sheet: s,
        rect,
        headers: true,
        totals: false,
        columns: vec!["A".into()],
        style: None,
        filter: None,
    };
    b.table(spec("T", Rect::new(0, 0, 2, 0))).unwrap();
    assert!(matches!(
        b.table(spec("t", Rect::new(0, 3, 2, 3))),
        Err(EditError::BadName(_))
    ));
    assert!(matches!(
        b.table(spec("U", Rect::new(2, 0, 4, 0))),
        Err(EditError::Compile(_))
    ));
    assert!(matches!(
        b.table(spec("V", Rect::new(0, 3, 0, 3))),
        Err(EditError::Compile(_))
    ));
}

#[test]
fn a_name_may_not_reuse_a_table_display_name() {
    let (mut b, s) = one_sheet();
    b.table(TableSpec {
        name: "Data".into(),
        sheet: s,
        rect: Rect::new(0, 0, 1, 0),
        headers: true,
        totals: false,
        columns: vec!["A".into()],
        style: None,
        filter: None,
    })
    .unwrap();
    b.name(NameSpec::new("data", "=1", None));
    let built = b.finish();
    assert_eq!(built.refused_names.len(), 1);
    assert!(built.model.names.get("DATA", None).is_none());
}

#[test]
fn objects_are_inserted_raw() {
    let (mut b, s) = one_sheet();
    b.constant(at(s, 0, 0), Value::from("link")).unwrap();
    b.merge(s, Rect::new(0, 0, 1, 1));
    b.merge(s, Rect::new(5, 5, 5, 5));
    b.merge(s, Rect::new(1, 1, 2, 2));
    b.hyperlink(
        s,
        crate::hyperlink::Hyperlink {
            id: 0,
            rect: Rect::cell(0, 0),
            address: "http://x".into(),
            sub_address: String::new(),
            screen_tip: None,
            name: None,
            shape: None,
        },
    );
    assert_eq!(b.note(at(s, 3, 3), "hi", "me", true, 0), Some(1));
    assert_eq!(b.note(at(s, 3, 3), "again", "me", true, 0), None);
    let g = b.sparkline_group(s, |id| SparkGroup::new(id, 1, false));
    assert_eq!(g, 1);
    b.row_height_h8(s, 2, 240);
    b.column_record(
        s,
        0,
        1,
        ColWidth {
            px: 100,
            user: true,
            best: false,
        },
        false,
    );
    b.hide_row(s, 7).unwrap();
    b.outline_levels(s, true, 3, 2, 2);
    b.page_break(s, true, 10);
    b.selection(s, Selection::cell(4, 4)).unwrap();
    assert!(b.selection(s, Selection::cell(2_000_000, 0)).is_err());
    let m = b.finish().model;

    assert_eq!(m.merges(s), [Rect::new(1, 1, 2, 2)]);
    assert_eq!(m.doc.hyperlinks(s).len(), 1);
    assert!(m.doc.note_at(s, 3, 3).is_some());
    assert_eq!(m.doc.spark_groups(s).len(), 1);
    assert!(m.views[&s].hidden_rows.contains(&7));
    assert!(m.doc.sheets[&s].row_h.contains_key(&2));
    assert_eq!(m.active_cell_of(s), (4, 4));
}

#[test]
fn data_validations_and_pivot_data_have_homes() {
    let (mut b, s) = one_sheet();
    b.data_validation(
        s,
        Dv {
            applies: vec![Rect::new(0, 0, 4, 0)],
            kind: 3,
            alert: 1,
            op: 0,
            f1: Some("\"a,b\"".into()),
            f2: None,
            ignore_blank: true,
            dropdown: true,
            show_input: false,
            show_error: true,
            input_title: String::new(),
            input_message: String::new(),
            error_title: String::new(),
            error_message: String::new(),
        },
    );
    assert!(b.pivots().tables.is_empty());
    assert!(b.slicer_caches().is_empty());
    b.range_filter(
        s,
        RangeFilterFile {
            rect: Rect::new(0, 0, 3, 1),
            columns: Vec::new(),
            sort: None,
        },
    );
    b.filter_mode(s);
    let built = b.finish();
    assert_eq!(built.model.doc().cfv_sheet(s).unwrap().dvs.len(), 1);
    assert_eq!(built.range_filters.len(), 1);
    assert_eq!(built.filter_modes, [s]);
}

#[test]
fn the_plan_decides_the_first_calculation() {
    let plan = |manual, kept| LoadPlan {
        manual,
        kept,
        calc_id: 191029,
        ..LoadPlan::default()
    };
    assert_eq!(
        plan(true, true).first_calc(),
        FirstCalc::KeepStale { pending: None }
    );
    assert_eq!(
        plan(true, false).first_calc(),
        FirstCalc::KeepStale {
            pending: Some(191029)
        }
    );
    assert_eq!(plan(false, true).first_calc(), FirstCalc::OpenLikeExcel);
    assert_eq!(plan(false, false).first_calc(), FirstCalc::Full);
}

#[test]
fn finish_applies_the_plans_settings() {
    let (mut b, s) = one_sheet();
    b.formula(at(s, 0, 0), "1", FormulaKind::Plain, None)
        .unwrap();
    *b.plan_mut() = LoadPlan {
        manual: true,
        kept: true,
        calc_id: 7,
        iterate: Some(Iterate {
            count: 50,
            delta: 0.01,
        }),
        precision_as_displayed: true,
        uncached_arrays: Vec::new(),
        always_recalc: vec![at(s, 0, 0)],
    };
    let built = b.finish();
    let st = &built.model.settings;
    assert_eq!(st.mode, CalcMode::Manual);
    assert!(st.iteration);
    assert_eq!((st.max_iterations, st.max_change), (50, 0.01));
    assert!(built.model.cellfmt.precision);
    assert_eq!(built.plan.always_recalc, [at(s, 0, 0)]);
    let auto = one_sheet().0.finish();
    assert_eq!(auto.model.settings.mode, CalcMode::Automatic);
}

#[test]
fn uncached_lists_the_formulas_with_no_stored_result_and_a_data_table_is_kept() {
    let (mut b, s) = one_sheet();
    b.formula(
        at(s, 0, 0),
        "1+1",
        FormulaKind::Plain,
        Some(Value::Number(5.0)),
    )
    .unwrap();
    b.formula(at(s, 1, 0), "2+2", FormulaKind::Plain, None)
        .unwrap();
    b.data_table(crate::DataTableSpec {
        sheet: s,
        rect: Rect::new(3, 3, 6, 4),
        row_input: None,
        col_input: Some(crate::datatable::TableInput::Deleted),
    });
    let built = b.finish();
    assert_eq!(built.uncached, [at(s, 1, 0)]);
    assert_eq!(built.data_tables.len(), 1);
}

#[test]
fn rich_text_runs_go_on_a_text_constant_only() {
    let (mut b, s) = one_sheet();
    b.constant(at(s, 0, 0), Value::from("abcd")).unwrap();
    b.formula(
        at(s, 1, 0),
        "\"abcd\"",
        FormulaKind::Plain,
        Some(Value::from("abcd")),
    )
    .unwrap();
    let run = Some(crate::rich::RunFont {
        font: xlcalc_core::style::Style::default().font,
        extra: Default::default(),
    });
    for r in 0..2 {
        b.rich_text(at(s, r, 0), &[(0, 2, run.clone())], None);
    }
    let built = b.finish();
    assert!(built
        .model
        .doc
        .rich
        .get(&s)
        .is_some_and(|m| m.contains_key(&(0, 0))));
    assert!(!built
        .model
        .doc
        .rich
        .get(&s)
        .is_some_and(|m| m.contains_key(&(1, 0))));
}

#[test]
fn hot_record_follows_the_cell() {
    use crate::workbook::Hot;
    let (mut b, s) = one_sheet();
    b.formula(at(s, 1, 2), "RAND()", FormulaKind::Plain, None)
        .unwrap();
    b.formula(
        at(s, 4, 0),
        "{1;2}",
        FormulaKind::Array(Rect::new(4, 0, 5, 0)),
        None,
    )
    .unwrap();
    let mut m = b.finish().model;
    assert_eq!(m.hot_mismatch(), None);
    let fid = m.formula_at(at(s, 1, 2)).unwrap();
    let block = m.formula_at(at(s, 4, 0)).unwrap();
    assert_eq!(m.hot(fid).addr(), at(s, 1, 2));
    assert!(!m.hot(fid).shaped());
    assert!(m.hot(block).legacy_array());

    {
        let mut f = m.formula_mut(fid);
        f.addr = at(s, 7, 3);
        f.spill = Some(Rect::new(7, 3, 8, 3));
    }
    assert_eq!(m.hot(fid).addr(), at(s, 7, 3));
    assert_eq!(m.hot(fid).shape(), Hot::SHAPE_SPILL);
    m.formula_mut(fid).value = Value::Array(Arc::new(xlcalc_core::Array::new(
        2,
        1,
        vec![Value::Number(1.0), Value::Number(2.0)],
    )));
    assert_eq!(
        m.hot(fid).shape(),
        Hot::SHAPE_SPILL | Hot::SHAPE_VALUE_ARRAY
    );
    {
        let mut f = m.formula_mut_quiet(fid);
        f.spill = None;
        f.value = Value::Number(1.0);
    }
    assert!(!m.hot(fid).shaped());

    *m.formula_value_mut(fid).value() = Value::Array(Arc::new(xlcalc_core::Array::new(
        1,
        1,
        vec![Value::Number(3.0)],
    )));
    assert_eq!(m.hot(fid).shape(), Hot::SHAPE_VALUE_ARRAY);
    *m.formula_value_mut(fid).value() = Value::Number(3.0);
    assert!(!m.hot(fid).shaped());
    assert_eq!(m.hot_mismatch(), None);

    m.set_class(fid, 5);
    m.formula_mut(fid).stored = 9;
    assert_eq!(m.hot(fid).class(), 5);
    let old = m.formula(fid).formula.clone();
    m.formula_mut(fid).formula = Arc::new(xlcalc_formula::formula::Formula {
        root: old.root.clone(),
        volatile: old.volatile,
        dynamic: old.dynamic.clone(),
        summary: Default::default(),
    });
    assert_eq!(m.hot(fid).class(), 0);

    m.take_formula(fid);
    assert_eq!(*m.hot(fid), Hot::default());
}
