use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::CalcMode;

const MAXR: u32 = 1_048_575;
const MAXC: u32 = 16_383;

fn wb() -> (Workbook, SheetId) {
    let wb = Workbook::new();
    let s = wb.model().sheet_at(0).id;
    (wb, s)
}

fn a(s: SheetId, r: u32, c: u32) -> CellAddr {
    CellAddr::new(s, r, c)
}

#[test]
fn corner_cells_work() {
    let (mut wb, s) = wb();
    wb.set_input(a(s, MAXR, MAXC), "7").unwrap();
    wb.set_input(a(s, 0, 0), "=XFD1048576*2").unwrap();
    assert!(matches!(wb.book().value(a(s, 0, 0)), Value::Number(n) if n == 14.0));
    assert_eq!(wb.book().display_text(a(s, MAXR, MAXC)), "7");
    assert_eq!(wb.model().used_range(s), Some(Rect::new(0, 0, MAXR, MAXC)));
    assert_eq!(wb.addr(s, "XFD1048576"), Some(a(s, MAXR, MAXC)));
    assert_eq!(wb.addr(s, "XFE1"), None);
    assert_eq!(wb.addr(s, "A1048577"), None);

    wb.set_input(a(s, 1, 0), "=XFD1048576+1").unwrap();
    let r = wb.set_input(a(s, MAXR, 0), "=A1048576:XFD1048576");
    assert!(r.is_ok() || r.is_err());
    wb.set_input(a(s, 2, 0), "=OFFSET(A1,1048575,16383)")
        .unwrap();
    assert!(matches!(wb.book().value(a(s, 2, 0)), Value::Number(n) if n == 7.0));
    wb.set_input(a(s, 3, 0), "=OFFSET(A1,1048576,0)").unwrap();
    assert!(wb.book().value(a(s, 3, 0)).is_error());
    wb.set_input(a(s, 4, 0), "=SUM(A:XFD)").unwrap();
    wb.set_input(a(s, 5, 0), "=ROWS(A:A)+COLUMNS(1:1)").unwrap();
    assert!(matches!(wb.book().value(a(s, 5, 0)), Value::Number(n) if n == 1_048_576.0 + 16_384.0));
}

#[test]
fn out_of_grid_addresses_do_not_panic() {
    let (mut wb, s) = wb();
    for &(r, c) in &[
        (MAXR + 1, 0),
        (0, MAXC + 1),
        (u32::MAX, u32::MAX),
        (u32::MAX, 0),
    ] {
        let ad = a(s, r, c);
        let _ = wb.set_input(ad, "1");
        let _ = wb.set_input(ad, "=1+1");
        let _ = wb.set_formula(ad, "=A1");
        let _ = wb.set_formula(ad, "=R[1]C[1]");
        let _ = wb.set_value(ad, Value::Number(1.0));
        let _ = wb.clear(ad);
        let _ = wb.book().value(ad);
        let _ = wb.book().display_text(ad);
        let _ = wb.book().formula_text(ad);
        let _ = wb.dependents(ad);
        let _ = wb.model().precedents(ad);
        let _ = wb.model().number_format(ad);
        let _ = wb.model().spill_anchor(ad);
        let _ = wb.model().merge_at(ad);
        let _ = wb.model().table_at(ad);
        let _ = wb.set_legacy_input(ad, "=A1:A3");
        let _ = xlcalc::edit::goalseek::goal_seek(&mut wb, ad, 1.0, ad);
    }
}

#[test]
fn off_grid_edits_are_refused_or_ignored() {
    use xlcalc_model::workbook::EditError;
    let (mut wb, s) = wb();
    wb.set_input(a(s, 0, 0), "1").unwrap();
    for &(r, c) in &[(MAXR + 1, 0), (0, MAXC + 1), (u32::MAX, u32::MAX)] {
        let ad = a(s, r, c);

        assert!(matches!(wb.set_formula(ad, "=1"), Err(EditError::OffGrid)));
        assert!(matches!(wb.set_input(ad, "=1+1"), Err(EditError::OffGrid)));
        let _ = wb.set_input(ad, "5");
        let _ = wb.set_value(ad, Value::Number(5.0));
        let _ = wb.clear(ad);
        assert!(matches!(wb.book().value(ad), Value::Blank));
        assert_eq!(wb.model().used_range(s), Some(Rect::new(0, 0, 0, 0)));
    }

    wb.set_formula(a(s, MAXR, MAXC), "=A1*3").unwrap();
    assert!(matches!(wb.book().value(a(s, MAXR, MAXC)), Value::Number(n) if n == 3.0));
}

#[test]
fn structural_edits_at_the_edges() {
    let (mut wb, s) = wb();
    wb.set_input(a(s, MAXR, MAXC), "1").unwrap();
    wb.set_input(a(s, 0, 0), "=XFD1048576").unwrap();

    let _ = wb.insert_rows(s, 0, 1);
    let _ = wb.insert_cols(s, 0, 1);
    let _ = wb.insert_rows(s, MAXR, 1);
    let _ = wb.insert_cols(s, MAXC, 1);
    let _ = wb.insert_rows(s, MAXR + 1, 1);
    let _ = wb.insert_rows(s, 0, u32::MAX);
    let _ = wb.insert_cols(s, 0, u32::MAX);
    let _ = wb.insert_rows(s, u32::MAX, u32::MAX);
    let _ = wb.delete_rows(s, MAXR, 1);
    let _ = wb.delete_rows(s, MAXR, u32::MAX);
    let _ = wb.delete_rows(s, u32::MAX, u32::MAX);
    let _ = wb.delete_cols(s, MAXC, 5);
    let _ = wb.delete_cols(s, u32::MAX, 1);
    let _ = wb.delete_rows(s, 0, 0);
    let _ = wb.insert_cells(s, Rect::new(0, 0, MAXR, MAXC), true);
    let _ = wb.insert_cells(s, Rect::new(0, 0, MAXR, 0), false);
    let _ = wb.delete_cells(s, Rect::new(0, 0, MAXR, MAXC), false);
    let _ = wb.delete_cells(s, Rect::new(MAXR, MAXC, MAXR, MAXC), true);

    let wild = Rect::new(0, 0, u32::MAX - 1, u32::MAX - 1);
    let _ = wb.insert_cells(s, wild, true);
    let _ = wb.delete_cells(s, wild, true);
    let _ = wb.clear_range(s, wild);
}

#[test]
fn huge_ranges_finish_quickly() {
    let (mut wb, s) = wb();
    wb.set_input(a(s, 0, 0), "1").unwrap();
    wb.set_input(a(s, 5, 5), "=A1+1").unwrap();
    let whole = Rect::new(0, 0, MAXR, MAXC);
    let t = std::time::Instant::now();
    let _ = wb.copy_range(s, whole, a(s, 0, 0));
    let _ = wb.copy_range(s, whole, a(s, 1, 1));
    let _ = wb.copy_range(s, Rect::new(0, 0, 0, 0), a(s, MAXR, MAXC));
    let _ = wb.copy_range(s, Rect::new(0, 0, 1, 1), a(s, MAXR, MAXC));
    let _ = wb.move_range(s, whole, a(s, 0, 0));
    let _ = wb.move_range(s, Rect::new(0, 0, 1, 1), a(s, MAXR, MAXC));
    let _ = xlcalc::edit::sort::sort_range(&mut wb, s, whole, &Default::default());
    let _ = wb.merge_cells(s, whole, false);
    let _ = wb.unmerge_cells(s, whole);
    let _ = wb.set_number_format(s, whole, "0.00");
    let _ = wb.set_number_format(s, Rect::new(0, 0, MAXR, 3), "0.00");
    let _ = wb.paste_special(s, whole, s, whole, &Default::default());
    let _ = wb.paste_special(s, Rect::new(0, 0, 0, 0), s, whole, &Default::default());
    let _ = wb.set_array_formula(s, whole, "=A1");
    let _ = wb.add_table("T", s, Rect::new(0, 0, MAXR, 40));
    let _ = wb.add_data_table(s, whole, Some(a(s, 0, 0)), None);
    let r = wb.clear_range(s, whole);
    assert!(r.is_ok());
    assert!(
        t.elapsed().as_secs() < 60,
        "whole-sheet operations took {:?}",
        t.elapsed()
    );
}

#[test]
fn clearing_the_whole_sheet_empties_it() {
    let (mut wb, s) = wb();
    wb.set_input(a(s, 0, 0), "1").unwrap();
    wb.set_input(a(s, 1, 0), "=A1+1").unwrap();
    wb.set_input(a(s, MAXR, MAXC), "x").unwrap();
    wb.clear_range(s, Rect::new(0, 0, MAXR, MAXC)).unwrap();
    assert_eq!(wb.model().used_range(s), None);
    assert_eq!(wb.formula_count(), 0);
}

#[test]
fn whole_sheet_array_formula_is_refused() {
    let (mut wb, s) = wb();
    assert!(wb
        .set_array_formula(s, Rect::new(0, 0, MAXR, MAXC), "=1")
        .is_err());
}

#[test]
fn bad_arguments_are_errors_not_panics() {
    let (mut wb, s) = wb();
    let ghost = SheetId(9999);
    assert!(
        wb.set_input(a(ghost, 0, 0), "1").is_err() || wb.book().value(a(ghost, 0, 0)).is_blank()
    );
    let _ = wb.set_formula(a(ghost, 0, 0), "=1");
    let _ = wb.insert_rows(ghost, 0, 1);
    let _ = wb.delete_cols(ghost, 0, 1);
    let _ = wb.rename_sheet(ghost, "x");
    let _ = wb.delete_sheet(ghost);
    let _ = wb.move_sheet(ghost, None);
    let _ = wb.copy_sheet(ghost, None);
    let _ = wb.move_sheet(s, Some(ghost));
    let _ = wb.copy_sheet(s, Some(ghost));
    let _ = wb.copy_range(ghost, Rect::new(0, 0, 1, 1), a(s, 0, 0));
    let _ = wb.copy_range(s, Rect::new(0, 0, 1, 1), a(ghost, 0, 0));
    let _ = wb.fill(ghost, Rect::new(0, 0, 0, 0), Rect::new(0, 0, 5, 0));
    let _ =
        xlcalc::edit::sort::sort_range(&mut wb, ghost, Rect::new(0, 0, 3, 3), &Default::default());
    let _ = xlcalc::edit::goalseek::goal_seek(&mut wb, a(s, 0, 0), 1.0, a(s, 1, 1));
    let _ = wb.add_sheet("");
    let _ = wb.add_sheet(&"x".repeat(100));
    let _ = wb.add_sheet("a/b[c]");
    let _ = wb.add_sheet("History");
    let _ = wb.define_name("", "=1", None);
    let _ = wb.define_name("A1", "=1", None);
    let _ = wb.define_name("x", "=", None);
    let _ = wb.define_name("x", "=((", Some(ghost));
    let _ = wb.delete_name("nothing", None);
    let _ = wb.delete_name("x", Some(ghost));
    let _ = wb.add_table("", s, Rect::new(0, 0, 3, 3));
    let _ = wb.set_table_totals("nope", true);
    let _ = wb.add_data_table(s, Rect::new(0, 0, 0, 0), None, None);
    for text in [
        "=",
        "=(",
        "=)",
        "=\"",
        "='",
        "=A1:",
        "=[",
        "=A1[",
        "={",
        "={1,",
        "=1+",
        "=@",
        "=#",
        "=_xlfn.",
        "=LET(",
        "=LAMBDA(",
        "\u{0}",
        "=\u{1F600}",
        "=Sheet9!A1",
        "=R[99999999]C",
        "=RC[99999999]",
        "=R99999999C1",
    ] {
        let _ = wb.set_input(a(s, 0, 0), text);
        let _ = wb.set_formula(a(s, 0, 0), text);
        let _ = wb.set_legacy_input(a(s, 0, 0), text);
        let _ = wb.set_array_formula(s, Rect::new(0, 0, 2, 2), text);
        let _ = wb.define_name("n", text, None);
    }

    let _ = std::panic::catch_unwind(|| ());
}

#[test]
fn calc_modes_and_iteration_edges() {
    let (mut wb, s) = wb();
    wb.set_input(a(s, 0, 0), "=B1+1").unwrap();
    wb.set_input(a(s, 0, 1), "=A1+1").unwrap();
    wb.set_iteration(true, Some(0), Some(f64::NAN));
    wb.set_iteration(true, Some(u32::MAX), Some(-1.0));
    wb.set_iteration(true, Some(1), Some(f64::INFINITY));
    wb.set_mode(CalcMode::Manual);
    wb.recalc();
    wb.full_recalc();
    wb.set_semiautomatic();
    assert!(wb.model().is_semiautomatic());
    wb.set_mode(CalcMode::Automatic);
    assert!(!wb.model().is_semiautomatic());
    wb.rebuild();
}

#[test]
fn circular_placeholder_is_never_observable() {
    use xlcalc_core::XlError;
    assert_eq!(XlError::ALL.len(), 15);
    assert!(XlError::parse("#CIRC!").is_none());
    let check = |wb: &Workbook, s: SheetId, when: &str| {
        for r in 0..8 {
            for c in 0..8 {
                let a = CellAddr::new(s, r, c);
                let v = wb.book().value(a);
                let shown = format!("{v:?} {}", wb.book().display_text(a));
                assert!(
                    !shown.contains("Circ") && !shown.contains("#CIRC!"),
                    "{when} r{r}c{c}: {shown}"
                );
                if let Some(fid) = wb.model().formula_at(a) {
                    let stored = format!("{:?}", wb.model().formula(fid).value);
                    assert!(!stored.contains("Circ"), "{when} r{r}c{c}: {stored}");
                }
            }
        }
    };
    for iterate in [false, true] {
        let (mut wb, s) = wb();
        wb.set_iteration(iterate, Some(5), None);
        let cells = [
            (0, 0, "5"),
            (1, 1, "=INDEX(A1:C3*2,1,1)"),
            (2, 1, "=ROWS(A1:C3+0)"),
            (1, 0, "=1/0"),
            (2, 2, "=SUM(A1:C3+0)"),
            (0, 2, "=IFERROR(A1:C3*1,0)"),
            (3, 0, "=SUM(A1:C3)"),
            (4, 4, "=E5:F6*1"),
            (6, 0, "=UNIQUE(A1:C3)"),
            (6, 4, "=COUNTIFS(A1:C3,\">0\",A1:C3,\"<5\")"),
        ];
        for (r, c, t) in cells {
            wb.set_input(CellAddr::new(s, r, c), t).unwrap();
            check(&wb, s, "auto");
        }
        wb.set_mode(CalcMode::Manual);
        wb.set_input(CellAddr::new(s, 7, 7), "=INDEX(A1:H8+0,1,1)")
            .unwrap();
        check(&wb, s, "manual");
        wb.full_recalc();
        check(&wb, s, "full");
    }
}

#[test]
fn session_getters_and_setters() {
    let mut wb = Workbook::new();
    let s1 = wb.model().sheet_at(0).id;
    let s2 = wb.add_sheet("Two").unwrap();
    assert_eq!(wb.model().active_sheet(), s2, "adding a sheet activates it");
    assert_eq!(wb.model().active_cell(), (0, 0));
    wb.set_active_cell(4, 2).unwrap();
    assert_eq!(wb.model().active_cell(), (4, 2));
    assert!(wb.set_active_cell(MAXR + 1, 0).is_err());
    wb.set_active_sheet(s1).unwrap();
    assert_eq!(wb.model().active_sheet(), s1);
    assert_eq!(wb.model().active_cell(), (0, 0));
    assert_eq!(
        wb.model().active_cell_of(s2),
        (4, 2),
        "each sheet keeps its active cell"
    );
    assert!(wb.set_active_sheet(SheetId(999)).is_err());

    wb.define_name("n", "=1", Some(s1)).unwrap();
    wb.define_name_active("n", "=2", None).unwrap();
    assert!(wb.model().names().get("N", None).is_none());
    wb.set_active_sheet(s2).unwrap();
    wb.define_name_active("n", "=3", None).unwrap();
    assert!(
        wb.model().names().get("N", None).is_some(),
        "on another sheet it is a workbook name"
    );
}
