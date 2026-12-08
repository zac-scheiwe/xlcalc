#[cfg(test)]
mod tests {
    use xlcalc::Workbook;
    use xlcalc_core::address::{CellAddr, Rect, SheetId};
    use xlcalc_core::Value;
    use xlcalc_model::workbook::CalcMode;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self, m: u32) -> u32 {
            self.0 = self
                .0
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            ((self.0 >> 33) % m as u64) as u32
        }
        fn pick<'a>(&mut self, xs: &[&'a str]) -> &'a str {
            xs[self.next(xs.len() as u32) as usize]
        }
    }

    const ROWS: u32 = 12;
    const COLS: u32 = 4;
    const NAMES: [&str; 5] = ["Na", "Nb", "Nc", "Nd", "Ne"];

    fn definition(g: &mut Rng) -> String {
        let sh = g.pick(&["Sheet1", "Sheet2", "Sheet3"]);
        let (r, c) = (g.next(ROWS) + 1, (b'A' + g.next(COLS) as u8) as char);
        match g.next(16) {
            0 => format!("={sh}!${c}${r}"),
            1 => format!("={sh}!$A${r}:$A${}", r + g.next(5)),
            2 => format!("={sh}!$B$1:$D$1"),
            3 => format!("={sh}!$A$1:$C$4"),
            4 => format!("={sh}!{c}{r}"),
            5 => format!("={sh}!${c}{r}"),
            6 => format!("={}", g.next(7)),
            7 => "=0.25".into(),
            8 => "=-3".into(),
            9 => format!("={}", g.pick(&NAMES)),
            10 => format!("={sh}!${c}${r}+1"),
            11 => "=\"txt\"".into(),
            12 => "=#REF!".into(),
            13 => format!("=Sheet1:Sheet2!${c}${r}"),
            14 => format!("={sh}!$A:$A"),
            _ => format!("=({sh}!${c}${r})"),
        }
    }

    fn formula(g: &mut Rng) -> String {
        let n = g.pick(&NAMES);
        let m = g.pick(&NAMES);
        let i = g.next(6);
        match g.next(18) {
            0 => format!("={n}"),
            1 => format!("={n}*2"),
            2 => format!("=INDEX({n},{i})"),
            3 => format!("=INDEX({n},{i},1)*{m}"),
            4 => format!("=SUM({n})"),
            5 => format!("={n}&\"x\""),
            6 => format!("=IF({n}>2,{m},0)"),
            7 => format!("=ROWS({n})"),
            8 => format!("=@{n}"),
            9 => format!("={n}+0"),
            10 => format!("={n}={m}"),
            11 => format!("=ISREF({n})"),
            12 => format!("=INDEX({n},{i})*INDEX({m},{i})*(1+{n})"),
            13 => format!("=Sheet2!{n}+1"),
            14 => format!("=-{n}"),
            15 => format!("=SUM({n},{m})+{n}"),
            16 => format!("=MAX({n})-{m}"),
            _ => format!("=IFERROR(INDEX({n},{i},{}),-1)", g.next(3)),
        }
    }

    struct Pair {
        wbs: [Workbook; 2],
    }

    impl Pair {
        fn sheets(&self) -> Vec<SheetId> {
            let m = &self.wbs[0].book().model;
            (0..m.sheet_count()).map(|i| m.sheet_at(i).id).collect()
        }

        fn step(&mut self, what: &str, op: impl Fn(&mut Workbook) -> String) {
            let outs: Vec<String> = self.wbs.iter_mut().map(&op).collect();
            assert_eq!(outs[0], outs[1], "report differs after {what}");
            assert_eq!(
                self.wbs[0].debug_chain(),
                self.wbs[1].debug_chain(),
                "chain differs after {what}"
            );
            for s in self.sheets() {
                for r in 0..ROWS + 4 {
                    for c in 0..COLS + 4 {
                        let at = CellAddr::new(s, r, c);
                        let (x, y) = (self.wbs[0].book().value(at), self.wbs[1].book().value(at));
                        let same = match (&x, &y) {
                            (Value::Number(p), Value::Number(q)) => p.to_bits() == q.to_bits(),
                            _ => format!("{x:?}") == format!("{y:?}"),
                        };
                        assert!(same, "{at:?}: {x:?} vs {y:?} after {what}");
                    }
                }
            }
        }
    }

    fn report(r: &xlcalc_model::workbook::RecalcReport) -> String {
        format!(
            "n={} changed={:?} circ={:?} sheets={:?}",
            r.evaluations, r.changed, r.circular, r.sheets
        )
    }

    fn scenario(seed: u64) {
        let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x96);
        let mk = |fast: bool| {
            let mut wb = Workbook::new();
            wb.add_sheet("Sheet2").unwrap();
            wb.add_sheet("Sheet3").unwrap();
            wb.settings_edit(|e| e.options().no_name_fast = !fast);
            if seed % 3 == 1 {
                wb.settings_edit(|e| e.set_multi_threaded(false));
            }
            wb.set_mode(if seed.is_multiple_of(4) {
                CalcMode::Manual
            } else {
                CalcMode::Automatic
            });
            wb
        };
        let mut p = Pair {
            wbs: [mk(true), mk(false)],
        };
        let scope = |g: &mut Rng, p: &Pair| -> Option<SheetId> {
            let s = p.sheets();
            match g.next(3) {
                0 => None,
                k => s.get(k as usize - 1).copied(),
            }
        };
        for s in p.sheets() {
            for r in 0..ROWS {
                for c in 0..COLS {
                    let v = Value::Number(f64::from(g.next(9)) - 2.0);
                    p.wbs
                        .iter_mut()
                        .for_each(|w| _ = w.set_value(CellAddr::new(s, r, c), v.clone()));
                }
            }
        }
        for _ in 0..8 {
            let (n, d, sc) = (g.pick(&NAMES), definition(&mut g), scope(&mut g, &p));
            p.step(&format!("define {n} {d} {sc:?}"), |w| {
                format!("{:?}", w.define_name(n, &d, sc).map(|r| report(&r)))
            });
        }
        for _ in 0..40 {
            let s = p.sheets();
            let at = CellAddr::new(
                s[g.next(s.len() as u32) as usize],
                g.next(ROWS),
                COLS + g.next(3),
            );
            let f = formula(&mut g);
            p.step(&format!("enter {at:?} {f}"), |w| {
                format!("{:?}", w.set_input(at, &f).map(|r| report(&r)))
            });
        }
        for _ in 0..40 {
            let s = p.sheets();
            let sheet = s[g.next(s.len() as u32) as usize];
            match g.next(12) {
                0..=2 => {
                    let at = CellAddr::new(sheet, g.next(ROWS), g.next(COLS));
                    let v = Value::Number(f64::from(g.next(9)) - 2.0);
                    p.step(&format!("value {at:?} {v:?}"), |w| {
                        report(&w.set_value(at, v.clone()))
                    });
                }
                3 => {
                    let at = CellAddr::new(sheet, g.next(ROWS), g.next(COLS));
                    p.step(&format!("text {at:?}"), |w| {
                        format!("{:?}", w.set_input(at, "abc").map(|r| report(&r)))
                    });
                }
                4 | 5 => {
                    let (n, d, sc) = (g.pick(&NAMES), definition(&mut g), scope(&mut g, &p));
                    p.step(&format!("define {n} {d} {sc:?}"), |w| {
                        format!("{:?}", w.define_name(n, &d, sc).map(|r| report(&r)))
                    });
                }
                6 => {
                    let (n, sc) = (g.pick(&NAMES), scope(&mut g, &p));
                    p.step(&format!("delete name {n} {sc:?}"), |w| {
                        format!("{:?}", w.delete_name(n, sc).map(|r| report(&r)))
                    });
                }
                7 => {
                    let r = g.next(ROWS - 2);
                    p.step(&format!("insert rows {sheet:?} {r}"), |w| {
                        format!("{:?}", w.insert_rows(sheet, r, 1).is_ok())
                    });
                    p.step("recalc", |w| report(&w.recalc()));
                }
                8 if s.len() > 2 && g.next(3) == 0 => {
                    p.step(&format!("delete sheet {sheet:?}"), |w| {
                        format!("{:?}", w.delete_sheet(sheet).map(|r| report(&r)))
                    });
                }
                9 if s.len() < 5 => {
                    p.step(&format!("copy sheet {sheet:?}"), |w| {
                        format!("{:?}", w.copy_sheet(sheet, None).is_ok())
                    });
                    p.step("recalc", |w| report(&w.recalc()));
                }
                10 => {
                    let r = g.next(ROWS - 2);
                    let rect = Rect::new(r, COLS + 3, r + 1, COLS + 3);
                    let f = formula(&mut g);
                    p.step(&format!("array {sheet:?} {rect:?} {f}"), |w| {
                        format!(
                            "{:?}",
                            w.set_array_formula(sheet, rect, &f).map(|r| report(&r))
                        )
                    });
                }
                _ => p.step("full", |w| report(&w.full_recalc())),
            }
        }
        p.step("final", |w| report(&w.full_recalc()));
    }

    #[test]
    fn name_fast_matches_name_frames() {
        for seed in 0..30 {
            scenario(seed);
        }
    }
}
