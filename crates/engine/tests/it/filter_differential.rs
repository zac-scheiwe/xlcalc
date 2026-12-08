use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::view::FilterSpec;
use xlcalc_model::workbook::CalcMode;

struct Rng(u64);
impl Rng {
    fn next(&mut self, n: u64) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0 % n
    }
}

fn fill(wb: &mut Workbook, s: SheetId, r: u32, c: u32, g: &mut Rng) {
    let at = CellAddr::new(s, r, c);
    match g.next(14) {
        0 | 1 => {}
        2..=4 => {
            wb.set_value(at, Value::Number((g.next(60) as f64) / 2.0));
        }
        5..=7 => {
            let t = match g.next(4) {
                0 => format!("K{}", g.next(12)),
                1 => format!(" k{} ", g.next(12)),
                _ => format!("k{}", g.next(12)),
            };
            wb.set_value(at, Value::from(t.as_str()));
        }
        8 => {
            wb.set_value(at, Value::Bool(g.next(2) == 0));
        }
        9 => {
            wb.set_formula(at, "=\"\"").unwrap();
        }
        10 => {
            wb.set_formula(at, if g.next(2) == 0 { "=NA()" } else { "=1/0" })
                .unwrap();
        }
        11 => {
            wb.set_value(at, Value::from(""));
        }
        _ => {
            let k = 1 + g.next(r as u64 + 1);
            wb.set_formula(at, &format!("=ROW()+{k}")).unwrap();
        }
    }
}

#[test]
fn nonblank_cells_answers_as_nonblank() {
    for seed in 1..=12u64 {
        let mut g = Rng(0x9e37_79b9_7f4a_7c15 ^ seed.wrapping_mul(0x1000_0001));
        let mut wb = Workbook::new();
        let s = wb.model().active_sheet();
        let rows = 40 + g.next(700) as u32;
        let cols = 1 + g.next(5) as u32;
        let dens = 5 + g.next(90);
        for r in 0..rows {
            let band = (r / 97) % 3 == 1;
            for c in 0..cols {
                if !band && g.next(100) < dens {
                    fill(&mut wb, s, r, c, &mut g);
                }
            }
        }
        if seed % 3 == 0 {
            let r = g.next(rows as u64) as u32;
            wb.set_formula(CellAddr::new(s, r, cols + 1), "=SEQUENCE(5,2)")
                .unwrap();
        }
        wb.full_recalc();
        let book = wb.book();
        let nb = book.nonblank_cells(s);
        let (h, w) = (rows + 10, cols + 4);
        for r in 0..h {
            for c in 0..w {
                assert_eq!(nb.at(r, c), book.nonblank(s, r, c), "seed {seed} {r},{c}");
            }
        }
        for _ in 0..300 {
            let c = g.next(w as u64) as u32;
            let (a, b) = (g.next(h as u64) as u32, g.next(h as u64) as u32);
            let (r0, r1) = (a.min(b), a.max(b));
            let want = (r0..=r1).find(|&r| book.nonblank(s, r, c));
            assert_eq!(
                nb.col_find(c, r0, r1),
                want,
                "seed {seed} col {c} {r0}..={r1}"
            );
            assert_eq!(nb.col_any(c, r0, r1), want.is_some());
            let r = g.next(h as u64) as u32;
            let (a, b) = (g.next(w as u64) as u32, g.next(w as u64) as u32);
            let (c0, c1) = (a.min(b), a.max(b));
            assert_eq!(
                nb.row_any(r, c0, c1),
                (c0..=c1).any(|c| book.nonblank(s, r, c)),
                "seed {seed} row {r} {c0}..={c1}"
            );
        }

        assert_eq!(nb.col_find(0, 5, 4), None);
        assert_eq!(nb.col_find(0, 1_048_000, 1_048_575), None);
    }
}

const CRITERIA: &[&str] = &[
    "k5", "K1*", "*3", "?2", ">10", "<7.5", ">=k3", "<>k2", "=", "<>", "=5", "5", "TRUE", "#N/A",
    "=*", ">0", "<>5", "=k1", " k4 ", "*",
];

fn script(seed: u64, reference: bool) -> (Vec<String>, u64) {
    let mut g = Rng(0x2545_f491_4f6c_dd1d ^ seed.wrapping_mul(0x9e37_79b9));
    let mut wb = Workbook::new();
    wb.edit_options_mut().no_visibility_prefilter = reference;
    let s = wb.model().active_sheet();
    let n = 20 + g.next(400) as u32;
    for (c, h) in ["a", "b", "c"].iter().enumerate() {
        wb.set_value(CellAddr::new(s, 0, c as u32), Value::from(*h));
    }
    for r in 1..=n {
        for c in 0..3 {
            fill(&mut wb, s, r, c, &mut g);
        }

        if g.next(3) == 0 {
            wb.set_formula(
                CellAddr::new(s, r, 6),
                &format!("=COUNTA(A{0}:C{0})", r + 1),
            )
            .unwrap();
        }
    }
    let with_subtotal = seed.is_multiple_of(2);
    if with_subtotal {
        let (a, b) = (1 + g.next(n as u64) as u32, 1 + g.next(n as u64) as u32);
        let (a, b) = (a.min(b) + 1, a.max(b) + 1);
        wb.set_formula(CellAddr::new(s, 0, 7), &format!("=SUBTOTAL(103,A{a}:C{b})"))
            .unwrap();
        wb.set_formula(
            CellAddr::new(s, 1, 7),
            &format!("=1+AGGREGATE(3,5,B{a}:B{b})"),
        )
        .unwrap();
        wb.set_formula(
            CellAddr::new(s, 2, 7),
            &format!("=SUBTOTAL(9,A2:A{})", n + 1),
        )
        .unwrap();
    }
    wb.set_formula(CellAddr::new(s, 3, 7), "=SUM(G:G)").unwrap();
    wb.full_recalc();
    wb.set_mode(if seed.is_multiple_of(3) {
        CalcMode::Manual
    } else {
        CalcMode::Automatic
    });
    let mut trace = Vec::new();
    let rect = Rect::new(0, 0, n, 2);
    let dump = |wb: &Workbook, trace: &mut Vec<String>, what: String| {
        let hidden: Vec<u32> = (0..=n + 2)
            .filter(|&r| wb.model().row_hidden(s, r))
            .collect();
        let vals: Vec<String> = (0..=n + 2)
            .flat_map(|r| (0..8).map(move |c| (r, c)))
            .map(|(r, c)| format!("{:?}", wb.book().value(CellAddr::new(s, r, c))))
            .collect();
        trace.push(format!(
            "{what}\nhidden {hidden:?}\nmodes {} {}\ndirty {:?}\n{}",
            wb.model().autofilter_mode(s),
            wb.model().filter_mode(s),
            wb.book().calc.state.dirty_list,
            vals.join("|")
        ));
    };
    for step in 0..10 {
        let what = match g.next(8) {
            0 => {
                let range = if g.next(2) == 0 {
                    rect
                } else {
                    let r = g.next(n as u64) as u32;
                    Rect::new(r, 0, r, 0)
                };
                format!(
                    "toggle {:?}",
                    wb.autofilter_toggle(s, range).map(|r| r.evaluations)
                )
            }
            1 => format!("show all {:?}", wb.show_all_data(s).map(|r| r.evaluations)),
            2 => {
                let r = 1 + g.next(n as u64) as u32;
                let c = g.next(3) as u32;
                let rep = wb.set_value(CellAddr::new(s, r, c), Value::Number(g.next(30) as f64));
                format!("set {r},{c} {} {:?}", rep.evaluations, rep.changed)
            }
            _ => {
                let c1 = CRITERIA[g.next(CRITERIA.len() as u64) as usize];
                let two = g.next(3) == 0;
                let c2 = CRITERIA[g.next(CRITERIA.len() as u64) as usize];
                let op = if g.next(2) == 0 { "and" } else { "or" };
                let field = 1 + g.next(3) as u32;
                let spec = FilterSpec {
                    field,
                    criteria1: Some(c1),
                    operator: Some(op),
                    criteria2: two.then_some(c2),
                    op_code: if two && op == "or" { 2 } else { 1 },
                    rich: false,
                };
                format!(
                    "filter {field} {c1:?} {op} {:?}: {:?}",
                    two.then_some(c2),
                    wb.autofilter(s, rect, None, spec).map(|r| (
                        r.evaluations,
                        r.changed,
                        r.sheets
                    ))
                )
            }
        };
        dump(&wb, &mut trace, format!("step {step}: {what}"));
        if seed.is_multiple_of(3) && step % 4 == 3 {
            let r = wb.recalc();
            dump(&wb, &mut trace, format!("recalc {}", r.evaluations));
        }
    }
    (trace, wb.edit_stats().visibility_prefilter_skips)
}

#[test]
fn visibility_prefilter_marks_the_same() {
    let (mut skips, mut filtered) = (0, 0);
    for seed in 0..24 {
        let (old, old_skips) = script(seed, true);
        let (new, new_skips) = script(seed, false);
        assert_eq!(old_skips, 0, "seed {seed}: the reference arm skipped");
        skips += new_skips;
        filtered += new
            .iter()
            .filter(|t| t.starts_with("step") && !t.contains("\nhidden []"))
            .count();
        assert_eq!(old.len(), new.len());
        for (a, b) in old.iter().zip(&new) {
            assert_eq!(a, b, "seed {seed}");
        }
    }
    assert!(skips > 0, "the prefilter never skipped");
    assert!(filtered > 40, "too few steps left rows hidden: {filtered}");
    println!("prefilter skips {skips}, steps with hidden rows {filtered}");
}
