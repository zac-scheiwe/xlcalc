#[cfg(test)]
mod tests {
    use xlcalc::Workbook;
    use xlcalc_core::address::{CellAddr, Rect, SheetId};
    use xlcalc_core::Value;
    use xlcalc_model::workbook::{CalcMode, RecalcReport};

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

    const ROWS: u32 = 18;
    const COLS: u32 = 6;

    fn a1(g: &mut Rng) -> String {
        format!(
            "{}{}",
            (b'A' + g.next(COLS) as u8) as char,
            g.next(ROWS) + 1
        )
    }

    fn input(g: &mut Rng) -> String {
        match g.next(22) {
            0 => format!("{}", g.next(4)),
            1 => "k1".into(),
            2 => format!("=SEQUENCE({},{})", 1 + g.next(3), 1 + g.next(3)),
            3 => format!("=SEQUENCE(MOD({},3)+1,2)", a1(g)),
            4 => format!("=SEQUENCE(2,MOD({},3)+1,{})", a1(g), a1(g)),
            5 => format!("=TEXTSPLIT(\"a,\"&{}&\",c\",\",\")", a1(g)),
            6 => format!("=TEXTSPLIT({}&\",x\",\",\")", a1(g)),
            7 => format!("=IF({}>1,SEQUENCE(3),{{1,2}})", a1(g)),
            8 => format!("={0}:{1}", a1(g), a1(g)),
            9 => format!("={}#", a1(g)),
            10 => format!("=SUM({}#)", a1(g)),
            11 => format!("=Sheet2!{}#*2", a1(g)),
            12 => format!("=ROWS(Sheet2!{}#)", a1(g)),
            13 => format!("={}+1", a1(g)),
            14 => format!("=UPPER(TEXTSPLIT(\"p q \"&{},\" \"))", a1(g)),
            15 => format!("=SORT(SEQUENCE(MOD({},4)+2,1,9,-1))", a1(g)),
            16 => format!("=IFERROR({}#,\"e\")", a1(g)),
            17 => format!("=TRANSPOSE({}:{})", a1(g), a1(g)),
            18 => format!("=CHOOSE(MOD({},2)+1,{{1;2}},{{\"x\",\"y\"}})", a1(g)),
            19 => format!("=FILTER(SEQUENCE(4),SEQUENCE(4)>MOD({},4),\"none\")", a1(g)),
            _ => format!("=TEXTSPLIT(\"u v w\",\" \")&{}", a1(g)),
        }
    }

    fn report(r: &RecalcReport) -> String {
        format!(
            "n={} changed={:?} circ={:?} sheets={:?}",
            r.evaluations, r.changed, r.circular, r.sheets
        )
    }

    struct Pair {
        wbs: [Workbook; 2],
        sheets: [SheetId; 2],
        rows: u32,
        cols: u32,
    }

    impl Pair {
        fn addr(&self, g: &mut Rng) -> CellAddr {
            CellAddr::new(self.sheets[g.next(2) as usize], g.next(ROWS), g.next(COLS))
        }

        fn state(&self, w: usize) -> String {
            let wb = &self.wbs[w];
            let book = wb.book();
            let mut out = format!("stores={}\n{}\n", book.calc.state.stores, wb.debug_chain());
            for &s in &self.sheets {
                let sh = book.model.sheet(s).unwrap();
                for c in 0..self.cols {
                    let (stamp, vstamp, _) = sh.cells.column_state(c);
                    out += &format!("col {s:?}/{c}: {stamp} {vstamp}\n");
                }
                out += &format!("spills {:?}\n", sh.spills);
                for r in 0..self.rows {
                    for c in 0..self.cols {
                        let at = CellAddr::new(s, r, c);
                        let v = match book.value(at) {
                            Value::Number(n) => format!("n{:x}", n.to_bits()),
                            v => format!("{v:?}"),
                        };
                        let cell = book.model.formula_at(at).map(|g| {
                            let f = book.model.formula(g);
                            let fh = book.model.hot(g);
                            format!(
                                "stored={} dirty={} kept={} src={} spill={:?} array={:?} seq={}",
                                f.stored,
                                fh.dirty,
                                fh.spill_kept,
                                fh.spill_src,
                                f.spill,
                                f.array,
                                fh.seq
                            )
                        });
                        out += &format!("{at:?} {v} {cell:?}\n");
                    }
                }
            }
            out
        }

        fn quiet(&mut self, what: &str, op: impl Fn(&mut Workbook) -> String) {
            let outs: Vec<String> = self.wbs.iter_mut().map(&op).collect();
            assert_eq!(outs[0], outs[1], "report differs after {what}");
        }

        fn step(&mut self, what: &str, op: impl Fn(&mut Workbook) -> String) {
            self.quiet(what, op);
            let (a, b) = (self.state(0), self.state(1));
            if a != b {
                let line = a
                    .lines()
                    .zip(b.lines())
                    .find(|(x, y)| x != y)
                    .map(|(x, y)| format!("{x}  vs  {y}"))
                    .unwrap_or_default();
                panic!("state differs after {what}: {line}");
            }
        }
    }

    fn pair(seed: u64, threads: usize, rows: u32, cols: u32) -> Pair {
        let mk = |fast: bool| {
            let mut wb = Workbook::new();
            wb.add_sheet("Sheet2").unwrap();
            wb.settings_edit(|e| {
                e.options().no_fast_spill_store = !fast;
                e.set_threads(threads);
            });
            wb
        };
        let (a, b) = (mk(true), mk(false));
        let sheets = [a.book().model.sheet_at(0).id, a.book().model.sheet_at(1).id];
        let mut p = Pair {
            wbs: [a, b],
            sheets,
            rows,
            cols,
        };
        let mode = if seed.is_multiple_of(3) {
            CalcMode::Manual
        } else {
            CalcMode::Automatic
        };
        p.wbs.iter_mut().for_each(|w| {
            w.set_mode(mode);
        });
        p
    }

    fn scenario(seed: u64) -> u64 {
        let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x5b111);
        let threads = if seed.is_multiple_of(2) { 1 } else { 4 };
        let mut p = pair(seed, threads, ROWS + 4, COLS + 4);
        for _ in 0..30 + g.next(40) {
            let at = p.addr(&mut g);
            let text = input(&mut g);
            p.step(&format!("enter {at:?} {text}"), |w| {
                w.set_input(at, &text)
                    .map(|r| report(&r))
                    .unwrap_or_default()
            });
        }
        p.step("first full", |w| report(&w.full_recalc()));
        for _ in 0..40 {
            let at = p.addr(&mut g);
            match g.next(12) {
                0..=2 => {
                    let v = match g.next(3) {
                        0 => Value::Number(f64::from(g.next(4))),
                        1 => Value::from("k1"),
                        _ => Value::from("z"),
                    };
                    p.step(&format!("value {at:?} {v:?}"), |w| {
                        report(&w.set_value(at, v.clone()))
                    });
                }
                3 | 4 => {
                    let text = input(&mut g);
                    p.step(&format!("input {at:?} {text}"), |w| {
                        w.set_input(at, &text)
                            .map(|r| report(&r))
                            .unwrap_or_default()
                    });
                }
                5 => p.step(&format!("clear {at:?}"), |w| report(&w.clear(at))),
                6 => {
                    let rect = Rect::new(at.row, at.col, at.row + g.next(2), at.col + 1);
                    let text = format!("=SEQUENCE(2,2)+{}", g.next(3));
                    p.step(&format!("array {at:?} {text}"), |w| {
                        w.set_array_formula(at.sheet, rect, &text)
                            .map(|r| report(&r))
                            .unwrap_or_else(|e| format!("{e:?}"))
                    });
                }
                7 => {
                    let dst = CellAddr::new(at.sheet, g.next(ROWS), g.next(COLS));
                    p.step(&format!("move {at:?} -> {dst:?}"), |w| {
                        w.move_range(at.sheet, Rect::new(at.row, at.col, at.row, at.col), dst)
                            .map(|r| report(&r))
                            .unwrap_or_else(|e| format!("{e:?}"))
                    });
                }
                8 | 9 => p.step("full", |w| report(&w.full_recalc())),
                _ => p.step("recalc", |w| report(&w.recalc())),
            }
        }
        p.step("final", |w| report(&w.full_recalc()));
        let reference = &p.wbs[1].book().calc.stats;
        assert_eq!(reference.spill_alone + reference.spill_same_hints, 0);
        p.wbs[0].book().calc.stats.spill_alone
    }

    #[test]
    fn spill_store_matches_the_reference() {
        let alone: u64 = (0..48).map(scenario).sum();
        assert!(alone > 100, "{alone} occupancy tests answered alone");
    }

    fn many(threads: usize, manual: bool) -> (u64, u64) {
        const N: u32 = 2600;
        let mut p = pair(if manual { 3 } else { 1 }, threads, N + 2, 8);
        let (s, s2) = (p.sheets[0], p.sheets[1]);
        for r in 0..N {
            let key = format!("k{}", r % 7);
            p.quiet("data", |w| {
                report(&w.set_value(CellAddr::new(s, r, 0), Value::from(key.as_str())))
            });
            let f = format!(
                "=TEXTSPLIT(A{0}&\",\"&$H$1&\",\"&MOD(ROW(),5),\",\")",
                r + 1
            );
            p.quiet("spill", |w| {
                w.set_input(CellAddr::new(s, r, 1), &f)
                    .map(|_| String::new())
                    .unwrap_or_default()
            });
        }
        for r in (0..N).step_by(97) {
            let f = format!("=Sheet1!B{}#", r + 1);
            p.quiet("reader", |w| {
                w.set_input(CellAddr::new(s2, r / 97, 0), &f)
                    .map(|r| report(&r))
                    .unwrap_or_default()
            });
        }
        let h1 = CellAddr::new(s, 0, 7);
        p.step("full", |w| report(&w.full_recalc()));
        p.step("full again", |w| report(&w.full_recalc()));
        for (k, what) in ["x", "y,z", "y", "", "w,v,u", "w"].iter().enumerate() {
            p.step(&format!("H1 {what}"), |w| {
                report(&w.set_value(h1, Value::from(*what)))
            });

            let at = CellAddr::new(s, 40 + k as u32 * 31, 3 + k as u32 % 2);
            p.step("block", |w| report(&w.set_value(at, Value::Number(1.0))));
            let below = CellAddr::new(s, 300 + k as u32, 4);
            p.step("block by spill", |w| {
                w.set_input(below, "=SEQUENCE(2)")
                    .map(|r| report(&r))
                    .unwrap_or_default()
            });
            p.step("recalc", |w| report(&w.recalc()));
            p.step("full", |w| report(&w.full_recalc()));
            p.step("unblock", |w| report(&w.clear(at)));
            p.step("unblock spill", |w| report(&w.clear(below)));
            p.step("recalc", |w| report(&w.recalc()));
        }
        p.step("final", |w| report(&w.full_recalc()));
        let reference = &p.wbs[1].book().calc.stats;
        assert_eq!(reference.spill_alone + reference.spill_same_hints, 0);
        let st = &p.wbs[0].book().calc.stats;
        (st.spill_alone, st.spill_same_hints)
    }

    #[test]
    fn many_spills_automatic_threads() {
        let (alone, hints) = many(4, false);
        assert!(alone > 10_000, "{alone} alone");
        assert!(hints > 10_000, "{hints} worker comparisons");
    }

    #[test]
    fn many_spills_manual_one_thread() {
        let (alone, _) = many(1, true);
        assert!(alone > 10_000, "{alone} alone");
    }
}
