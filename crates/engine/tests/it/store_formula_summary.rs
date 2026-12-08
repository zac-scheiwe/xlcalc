use xlcalc::edit::sort::{sort_range, SortKey, SortSpec};
use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_model::workbook::{CellStore, Entry, BLOCK_BITS};

struct Rng(u64);
impl Rng {
    fn next(&mut self, m: u32) -> u32 {
        self.0 = self
            .0
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        ((self.0 >> 33) % m as u64) as u32
    }
}

fn check(cells: &CellStore, g: &mut Rng, what: &str) {
    for (ci, c) in cells.cols.iter().enumerate() {
        let mut total = 0;
        for (bi, b) in c.blocks.iter().enumerate() {
            let n = b.as_ref().map_or(0, |b| {
                b.cells
                    .iter()
                    .filter(|e| matches!(e, Some(Entry::Formula(_))))
                    .count() as u32
            });
            assert_eq!(b.as_ref().map_or(0, |b| b.formulas), n, "{what}: col {ci}");
            let bit = c
                .formula_blocks
                .get(bi >> 6)
                .is_some_and(|w| w & (1 << (bi & 63)) != 0);
            assert_eq!(bit, n > 0, "{what}: col {ci} block {bi}");
            total += n;
        }
        assert_eq!(c.formulas, total, "{what}: col {ci}");
    }
    for _ in 0..20 {
        let col = g.next(COLS + 2);
        let (a, b) = (g.next(TALL + 300), g.next(TALL + 300));
        let (r0, r1) = (a.min(b), a.max(b));
        let mask = (1 << BLOCK_BITS) - 1;
        let scan =
            (r0 & !mask..=r1 | mask).any(|r| matches!(cells.get(r, col), Some(Entry::Formula(_))));
        assert_eq!(
            cells.column_has_formula(col, r0, r1),
            scan,
            "{what}: col {col} rows {r0}..={r1}"
        );
    }
}

const COLS: u32 = 6;

const ROWS: u32 = 1200;

const TALL: u32 = 40_000;

fn addr(g: &mut Rng, s: SheetId) -> CellAddr {
    let row = if g.next(8) == 0 {
        g.next(TALL)
    } else {
        g.next(ROWS)
    };
    CellAddr::new(s, row, g.next(COLS))
}

fn input(g: &mut Rng, at: CellAddr) -> String {
    let row = at.row + 1;
    match g.next(6) {
        0 => format!("{}", g.next(100)),
        1 => "k".to_string(),
        2 => format!("=A{}+1", 1 + g.next(row.max(2) - 1)),
        3 => format!("=SUM(A1:A{})", 1 + g.next(ROWS)),
        4 => format!("=MATCH({},A1:A{},1)", g.next(50), ROWS),
        _ => format!("=ROW()*{}", g.next(5)),
    }
}

fn scenario(seed: u64) {
    let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x113);
    let mut wb = Workbook::new();
    let s = wb.book().model.sheet_at(0).id;

    for r in 0..ROWS {
        for c in 0..COLS {
            let at = CellAddr::new(s, r, c);
            let text = if (r + c + seed as u32).is_multiple_of(3) {
                format!("={}+ROW()", c)
            } else {
                format!("{}", (r * 7 + c) % 50)
            };
            let _ = wb.set_input(at, &text);
        }
    }
    check(&wb.book().model.sheet(s).unwrap().cells, &mut g, "start");
    for step in 0..60 {
        let at = addr(&mut g, s);
        let what = match g.next(14) {
            0..=2 => {
                let text = input(&mut g, at);
                let _ = wb.set_input(at, &text);
                format!("input {at:?} {text}")
            }
            3 => {
                wb.clear(at);
                format!("clear {at:?}")
            }
            4 => {
                let rect = Rect::new(at.row, 0, at.row + g.next(300), at.col);
                let _ = wb.clear_range(s, rect);
                format!("clear_range {rect:?}")
            }
            5 => {
                let n = 1 + g.next(300);
                let _ = wb.insert_rows(s, at.row, n);
                format!("insert_rows {} {n}", at.row)
            }
            6 => {
                let n = 1 + g.next(300);
                let _ = wb.delete_rows(s, at.row, n);
                format!("delete_rows {} {n}", at.row)
            }
            7 => {
                let _ = wb.insert_cols(s, at.col, 1);
                format!("insert_cols {}", at.col)
            }
            8 => {
                let _ = wb.delete_cols(s, at.col, 1);
                format!("delete_cols {}", at.col)
            }
            9 | 10 => {
                let rect = Rect::new(g.next(200), 0, ROWS - 1 - g.next(200), COLS - 1);
                let spec = SortSpec {
                    keys: vec![SortKey {
                        index: g.next(COLS),
                        descending: g.next(2) == 1,
                        color: None,
                    }],
                    ..Default::default()
                };
                let _ = sort_range(&mut wb, s, rect, &spec);
                format!("sort {rect:?}")
            }
            11 | 12 => {
                let h = g.next(400);
                let src = Rect::new(at.row, at.col, at.row + h, at.col);
                let dst = CellAddr::new(s, g.next(ROWS + 2000), g.next(COLS));
                let _ = wb.move_range(s, src, dst);
                format!("move {src:?} -> {dst:?}")
            }
            _ => {
                let rect = Rect::new(at.row, at.col, at.row + g.next(3), at.col + 1);
                let _ = wb.set_array_formula(s, rect, "=ROW(A1:A4)");
                format!("array {rect:?}")
            }
        };
        let what = format!("seed {seed} step {step}: {what}");
        check(&wb.book().model.sheet(s).unwrap().cells, &mut g, &what);
    }
}

#[test]
fn formula_summary_matches_a_recount_after_every_edit() {
    for seed in 0..8 {
        scenario(seed);
    }
}
