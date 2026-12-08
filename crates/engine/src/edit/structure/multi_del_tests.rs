use xlcalc_core::address::{Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_formula::edit_geom::DelRows;

#[test]
fn del_rect_equals_the_deletes_in_turn() {
    let n = 9u32;
    let mut checked = 0;
    for mask in 1u32..(1 << n) {
        let rows: Vec<u32> = (0..n).filter(|r| mask >> r & 1 == 1).collect();
        let d = DelRows::new(&rows, Default::default());
        for r0 in 0..n + 2 {
            for r1 in r0..n + 2 {
                for (c0, c1) in [(0, 0), (2, 5)] {
                    let rect = Rect::new(r0, c0, r1, c1);
                    let want = d.folded(SheetId(0), &rect);
                    let got = d.rect(SheetId(0), &rect);
                    assert_eq!(got, want, "rows {rows:?} rect {rect:?}");
                    if let Some(f) = d.fast_rect(&rect) {
                        assert_eq!(Some(f), want, "fast: rows {rows:?} rect {rect:?}");
                    }
                    checked += 1;
                }
            }
        }
    }
    assert!(checked > 60_000);
}

#[test]
fn del_rect_at_the_edges_of_the_grid() {
    let last = MAX_ROWS - 1;
    let d = DelRows::new(&[2, 3, 7, 1000], Default::default());
    for rect in [
        Rect::new(0, 3, last, 3),
        Rect::new(5, 0, last, MAX_COLS - 1),
        Rect::new(last, 0, last, 0),
        Rect::new(last - 3, 1, last, 1),
        Rect::new(0, 0, 0, MAX_COLS - 1),
        Rect::new(2, 0, 3, 5),
        Rect::new(1, 0, 3, 5),
    ] {
        assert_eq!(
            d.rect(SheetId(0), &rect),
            d.folded(SheetId(0), &rect),
            "{rect:?}"
        );
    }
}
