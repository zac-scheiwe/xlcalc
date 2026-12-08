#[cfg(test)]
mod tests {
    use xlcalc::Workbook;
    use xlcalc_core::address::{CellAddr, SheetId};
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

    const ROWS: u32 = 16;
    const COLS: u32 = 4;

    fn a1(g: &mut Rng) -> String {
        format!(
            "{}{}",
            (b'A' + g.next(COLS) as u8) as char,
            g.next(ROWS) + 1
        )
    }

    fn operand(g: &mut Rng) -> String {
        match g.next(6) {
            0 => format!("{}", g.next(5)),
            1 => "\"k1\"".into(),
            2 => format!("Sheet2!{}", a1(g)),
            _ => a1(g),
        }
    }

    fn input(g: &mut Rng) -> String {
        match g.next(40) {
            0 => format!("{}", g.next(4)),
            1 => "k12".into(),
            2 => "abc".into(),
            3 => "TRUE".into(),
            4 => "FALSE".into(),
            5 => "#N/A".into(),
            6 => format!("=LEFT({},2)", a1(g)),
            7 => format!("=MID({},2,3)", a1(g)),
            8 => format!("=SUBSTITUTE({},\"k\",\"key\")", a1(g)),
            9 => format!("=UPPER({})", a1(g)),
            10 => format!("={}&\"x\"", a1(g)),
            11 => format!("={}&{}", a1(g), operand(g)),
            12 => format!("={}>{}", a1(g), operand(g)),
            13 => format!("=ISNUMBER({})", a1(g)),
            14 => format!("=AND({},{})", a1(g), a1(g)),
            15 => format!("=NOT({})", a1(g)),
            16 => format!("={}/{}", a1(g), a1(g)),
            17 => "=NA()".into(),
            18 => format!("={}+1", a1(g)),
            19 => format!("=IF({}>1,\"big\",{})", a1(g), a1(g)),
            20 => format!("=IF(ISERROR({0}),\"err\",{0})", a1(g)),
            21 => format!("=IFERROR({}*1,\"t\")", a1(g)),
            22 => format!("=IFS({}<1,TRUE,{}<2,\"b\",TRUE,1/0)", a1(g), a1(g)),
            23 => format!("={}", a1(g)),
            24 => format!("=Sheet2!{}", a1(g)),
            25 => format!("=SEQUENCE({})", 2 + g.next(3)),
            26 => format!("=TEXT({},\"0.0\")", a1(g)),
            27 => format!("=EXACT({},{})", a1(g), operand(g)),
            28 => format!("=INDIRECT(\"A\"&{})&\"\"", 1 + g.next(ROWS)),
            29 => format!("=CHOOSE(1+MOD({},3),\"a\",TRUE,#VALUE!)", a1(g)),
            30 => format!("=LEN({})&\"\"", a1(g)),
            31 => format!("=T({})", a1(g)),
            32 => format!("=REPT(\"z\",MOD({},3))", a1(g)),
            33 => format!("=ERROR.TYPE({})", a1(g)),
            34 => format!("=ISBLANK({})", a1(g)),
            35 => format!("={0}:{0}", a1(g)),
            36 => format!("=TEXTJOIN(\",\",TRUE,{}:{})", a1(g), a1(g)),
            37 => format!("=CONCAT({},{})", a1(g), operand(g)),
            38 => format!("=SUM({})", a1(g)),
            _ => format!("=IF({}=\"k1\",FALSE,\"no\")", a1(g)),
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
                for c in 0..COLS + 4 {
                    let (stamp, vstamp, _) = sh.cells.column_state(c);
                    out += &format!("col {s:?}/{c}: {stamp} {vstamp}\n");
                }
                out += &format!("spills {:?}\n", sh.spills);
                for r in 0..ROWS + 6 {
                    for c in 0..COLS + 4 {
                        let at = CellAddr::new(s, r, c);
                        let v = book.value(at);
                        let v = match v {
                            Value::Number(n) => format!("n{:x}", n.to_bits()),
                            v => format!("{v:?}"),
                        };
                        let cell = book.model.formula_at(at).map(|g| {
                            let f = book.model.formula(g);
                            let fh = book.model.hot(g);
                            format!(
                                "stored={} dirty={} active={} kept={} src={} retry={} spill={:?} \
                                 array={:?} partial={} pass={} seq={}",
                                f.stored,
                                fh.dirty,
                                fh.active,
                                fh.spill_kept,
                                fh.spill_src,
                                fh.member_retry,
                                f.spill,
                                f.array,
                                f.partial.is_some(),
                                fh.circular_pass,
                                fh.seq
                            )
                        });
                        out += &format!("{at:?} {v} {cell:?}\n");
                    }
                }
            }
            out
        }

        fn step(&mut self, what: &str, op: impl Fn(&mut Workbook) -> String) {
            let outs: Vec<String> = self.wbs.iter_mut().map(&op).collect();
            assert_eq!(outs[0], outs[1], "report differs after {what}");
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

    fn scenario(seed: u64) -> (u64, u64) {
        let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x5707e);
        let mk = |plain: bool| {
            let mut wb = Workbook::new();
            wb.add_sheet("Sheet2").unwrap();
            wb.settings_edit(|e| e.options().no_plain_store = !plain);
            wb
        };
        let (a, b) = (mk(true), mk(false));
        let sheets = [a.book().model.sheet_at(0).id, a.book().model.sheet_at(1).id];
        let mut p = Pair {
            wbs: [a, b],
            sheets,
        };
        let mode = if seed.is_multiple_of(3) {
            CalcMode::Manual
        } else {
            CalcMode::Automatic
        };
        if seed % 4 == 1 {
            p.wbs
                .iter_mut()
                .for_each(|w| w.settings_edit(|e| e.set_multi_threaded(false)));
        }
        p.wbs.iter_mut().for_each(|w| {
            w.set_mode(mode);
        });
        for _ in 0..40 + g.next(80) {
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
            match g.next(10) {
                0 | 1 => {
                    let v = match g.next(5) {
                        0 => Value::Number(f64::from(g.next(4))),
                        1 => Value::from("k1"),
                        2 => Value::from("k12x"),
                        3 => Value::Bool(g.next(2) == 0),
                        _ => Value::Error(xlcalc_core::XlError::NA),
                    };
                    p.step(&format!("value {at:?} {v:?}"), |w| {
                        report(&w.set_value(at, v.clone()))
                    });
                }
                2..=4 => {
                    let text = input(&mut g);
                    p.step(&format!("input {at:?} {text}"), |w| {
                        w.set_input(at, &text)
                            .map(|r| report(&r))
                            .unwrap_or_default()
                    });
                }
                5 => p.step(&format!("clear {at:?}"), |w| report(&w.clear(at))),
                6 | 7 => p.step("full", |w| report(&w.full_recalc())),
                8 => p.step("recalc", |w| report(&w.recalc())),
                _ => {
                    let r = g.next(ROWS - 2);
                    p.step("insert", |w| {
                        format!("{:?}", w.insert_rows(at.sheet, r, 1).is_ok())
                    });
                    p.step("recalc", |w| report(&w.recalc()));
                }
            }
        }
        p.step("final", |w| report(&w.full_recalc()));
        assert_eq!(p.wbs[1].book().calc.stats.plain_stores, 0);
        assert_eq!(p.wbs[1].book().calc.stats.plain_roots, 0);
        let st = &p.wbs[0].book().calc.stats;
        (st.plain_stores, st.plain_roots)
    }

    #[test]
    fn plain_store_matches_the_full_store() {
        let (plain, roots) = (0..60)
            .map(scenario)
            .fold((0, 0), |(a, b), (c, d)| (a + c, b + d));
        assert!(plain > 1000, "{plain} plain stores");
        assert!(roots > 100, "{roots} plain roots");
    }

    #[test]
    fn plain_store_reports_changed_scalars_in_order() {
        let mk = |plain: bool| {
            let mut wb = Workbook::new();
            wb.settings_edit(|e| e.options().no_plain_store = !plain);
            wb
        };
        let mut p = {
            let a = mk(true);
            let s = a.book().model.sheet_at(0).id;
            Pair {
                wbs: [a, mk(false)],
                sheets: [s, s],
            }
        };
        let s = p.sheets[0];
        for r in 0..ROWS {
            let v = format!("k{r}");
            p.step("data", |w| {
                report(&w.set_value(CellAddr::new(s, r, 0), Value::from(v.as_str())))
            });
            let f = [
                format!("=LEFT(A{},2)", r + 1),
                format!("=A{}=\"k3\"", r + 1),
                format!("=IF(LEN(A{})>2,1/0,\"s\")", r + 1),
            ];
            for (c, f) in f.iter().enumerate() {
                p.step(f, |w| {
                    w.set_input(CellAddr::new(s, r, 1 + c as u32), f)
                        .map(|r| report(&r))
                        .unwrap_or_default()
                });
            }
        }
        for k in 0..6 {
            p.step("full", |w| report(&w.full_recalc()));
            let at = CellAddr::new(s, k * 3 % ROWS, 0);
            let v = format!("k{}", 10 + k);
            p.step("edit", |w| {
                report(&w.set_value(at, Value::from(v.as_str())))
            });
        }
        assert!(p.wbs[0].book().calc.stats.plain_stores >= 6 * 3 * u64::from(ROWS));
        assert_eq!(p.wbs[1].book().calc.stats.plain_stores, 0);
    }
}
