use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect};

fn check(wb: &Workbook, what: &str) {
    if let Err(e) = wb.check_invariants() {
        panic!("after {what}:\n{e}");
    }
}

fn book(threads: usize, rows: u32) -> Workbook {
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.set_threads(threads));
    let s = wb.model().sheet_at(0).id;
    let at = |r: u32, c: u32| CellAddr::new(s, r, c);
    for r in 0..rows {
        wb.set_input(at(r, 0), &format!("{}", r + 1)).unwrap();
        let f = match r % 4 {
            0 => format!("=A{}*RAND()", r + 1),
            1 => format!("=TODAY()+A{}", r + 1),
            2 => format!("=IF(NOW()>A{},1,0)", r + 1),
            _ => format!("=A{}*2", r + 1),
        };
        wb.set_input(at(r, 1), &f).unwrap();
    }
    wb.set_input(at(0, 4), "=SEQUENCE(3)").unwrap();
    wb.set_input(at(0, 5), "=SEQUENCE(2,2)").unwrap();
    wb.set_input(at(1, 6), "x").unwrap();
    wb.set_array_formula(s, Rect::new(0, 7, 2, 7), "=A1:A3*10")
        .unwrap();
    wb.set_input(at(0, 8), "=OFFSET(A1,1,0)").unwrap();

    wb.set_array_formula(s, Rect::new(5, 10, 7, 10), "=IF(ROW(K6:K8)=6,K7,1)")
        .unwrap();
    wb
}

fn edits(wb: &mut Workbook) {
    let s = wb.model().sheet_at(0).id;
    let at = |r: u32, c: u32| CellAddr::new(s, r, c);
    check(wb, "entry");
    wb.full_recalc();
    check(wb, "full recalc");
    wb.insert_rows(s, 0, 2).unwrap();
    check(wb, "insert rows");
    wb.delete_rows(s, 0, 1).unwrap();
    check(wb, "delete rows");
    wb.insert_cols(s, 2, 1).unwrap();
    check(wb, "insert cols");
    wb.move_range(s, Rect::new(0, 5, 4, 9), at(10, 12)).unwrap();
    check(wb, "move");
    wb.insert_rows_multi(s, &[(1, 1), (4, 2)]).unwrap();
    check(wb, "insert rows multi");

    wb.set_input(at(0, 1), "=A1+1").unwrap();
    wb.set_input(at(3, 1), "=A4+RAND()").unwrap();
    check(wb, "overwrites");
    wb.set_input(at(1, 4), "block").unwrap();
    check(wb, "spill blocked");
    wb.clear(at(1, 4));
    check(wb, "spill freed");
    wb.set_input(at(0, 4), "=1").unwrap();
    check(wb, "spill gone");
    wb.recalc();
    wb.full_recalc();
    check(wb, "recalc");
}

#[test]
fn small_book_one_thread() {
    let mut wb = book(1, 12);
    edits(&mut wb);
}

#[test]
fn small_book_threads() {
    let mut wb = book(4, 12);
    edits(&mut wb);
}

#[test]
fn big_book_threads() {
    let mut wb = book(4, 3000);
    edits(&mut wb);
}
