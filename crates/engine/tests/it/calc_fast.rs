#[cfg(test)]
mod tests {
    use xlcalc::Workbook;
    use xlcalc_core::address::CellAddr;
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
    }

    const ROWS: u32 = 20;
    const COLS: u32 = 3;

    fn a1(g: &mut Rng) -> String {
        format!(
            "{}{}",
            (b'A' + g.next(COLS) as u8) as char,
            g.next(ROWS) + 1
        )
    }

    fn operand(g: &mut Rng) -> String {
        match g.next(8) {
            0 => format!("{}", g.next(5)),
            1 => "0.1".into(),
            2 => format!("Sheet2!{}", a1(g)),
            3 => format!("-{}", g.next(3)),
            4 if g.next(2) == 0 => ERRS[g.next(ERRS.len() as u32) as usize].into(),
            _ => a1(g),
        }
    }

    const ERRS: [&str; 7] = [
        "#NULL!", "#DIV/0!", "#VALUE!", "#REF!", "#NAME?", "#NUM!", "#N/A",
    ];

    fn input(g: &mut Rng) -> String {
        match g.next(95) {
            0 => format!("{}", g.next(9)),
            1 => "0.3".into(),
            2 => "text".into(),
            3 => "TRUE".into(),
            4 => "=1/0".into(),
            5 => format!("=SEQUENCE({})", 2 + g.next(3)),
            6 => format!("=SUM({}:{})", a1(g), a1(g)),
            7 => format!("=({}+1)", a1(g)),
            8 => format!("=\"x\"&{}", a1(g)),
            9 => format!("=-{}", a1(g)),
            10 => format!("={}", a1(g)),
            11 => format!("=Sheet2!{}", a1(g)),
            12..=14 => {
                let ops = ["+", "-", "*", "/", "^"];
                format!("={}{}{}", a1(g), ops[g.next(5) as usize], operand(g))
            }
            15 => format!("={}-{}", a1(g), a1(g)),
            16 => format!("=0.1+{}", a1(g)),
            17 => format!("={}-0.3", a1(g)),
            18 => format!("=INDIRECT(\"{}\")+1", a1(g)),
            19 => format!("={}+RAND()*0", a1(g)),
            20 => format!("=({})", a1(g)),
            21 => format!("= {} + {} ", a1(g), operand(g)),
            22 => format!("={}%", a1(g)),
            23 => format!("=+{}*{}%", a1(g), operand(g)),
            24 => format!("={}{}{}", a1(g), CMP[g.next(6) as usize], operand(g)),
            25 => format!("=({}+{})*{}", a1(g), operand(g), operand(g)),
            26 => format!("={}+{}*{}", a1(g), a1(g), operand(g)),
            27 => format!(
                "=IF({}{}{},{},{})",
                a1(g),
                CMP[g.next(6) as usize],
                operand(g),
                operand(g),
                operand(g)
            ),
            28 => format!("=ABS({})", expr(g)),
            29 => format!("=ROUND({},{})", expr(g), g.next(4)),
            30 => format!(
                "={}({})",
                ["MIN", "MAX", "SUM"][g.next(3) as usize],
                args(g)
            ),
            31 => format!("=N({})", a1(g)),
            32 => format!("=-({}-{})", a1(g), a1(g)),
            33 => format!(
                "={}({})*2",
                ["MIN", "MAX", "SUM"][g.next(3) as usize],
                args(g)
            ),
            34 => format!("=IF({}>{},{}&\"\",1)", a1(g), a1(g), a1(g)),
            35 => format!("=TEXT({},\"0.00\")&\"x\"", a1(g)),
            36 => format!("=TEXT({}*{},\"0.0\")", a1(g), operand(g)),
            37 => format!(
                "=\"a\"&TEXT({},\"#,##0\")&\"-\"&TEXT({},\"0%\")",
                a1(g),
                a1(g)
            ),
            38 => format!("=TEXT({},\"yyyy-mm-dd\")", a1(g)),
            39 => format!("=TEXT({},\"[h]:mm\")&\"\"", a1(g)),
            40 => format!("=TEXT({0},\"0.00;;@\")&TEXT(-{0},\"General\")", a1(g)),
            41 => format!("=TEXT({},\"0.0.0[\")", a1(g)),
            42 => format!("=TEXT({},\"\")&TEXT({},\"@\")", a1(g), a1(g)),
            43 => format!(
                "=IF(AND({}{}{},OR({}{}{},{}<>\"text\")),{},{})",
                a1(g),
                CMP[g.next(6) as usize],
                operand(g),
                a1(g),
                CMP[g.next(6) as usize],
                operand(g),
                a1(g),
                expr(g),
                operand(g)
            ),
            44 => format!(
                "=CHOOSE(MOD({},3)+1,{},{},{})",
                a1(g),
                operand(g),
                a1(g),
                expr(g)
            ),
            45 => format!("=SQRT({})*LN({}+1)", a1(g), a1(g)),
            46 => format!("=LET(x,{}*2,y,{}+1,x*y+x)", a1(g), operand(g)),
            47 => format!("=NOT({}{}{})", a1(g), CMP[g.next(6) as usize], operand(g)),
            48 => format!("={}{}\"text\"", a1(g), CMP[g.next(6) as usize]),
            49 => format!("=\"Text\"{}{}", CMP[g.next(6) as usize], a1(g)),
            50 => format!("=AND({}>1,{})", a1(g), a1(g)),
            51 => format!("=IF({}=\"text\",{},{}+1)", a1(g), a1(g), a1(g)),
            52 => format!(
                "=MOD({},{})+MOD(-{},{})",
                a1(g),
                operand(g),
                a1(g),
                operand(g)
            ),
            53 => format!(
                "=IF(OR({}<{},{}=\"text\"),{},{}*{})",
                a1(g),
                a1(g),
                a1(g),
                a1(g),
                operand(g),
                a1(g)
            ),
            54 => format!(
                "=LET(a,{},b,IF(a>{},a,{}),b+a*{})",
                a1(g),
                operand(g),
                a1(g),
                operand(g)
            ),
            55 => format!("=CHOOSE({},{},{},{})", operand(g), a1(g), a1(g), a1(g)),
            56 => format!("=IF({}>{},{},{})", a1(g), operand(g), a1(g), a1(g)),
            57 => format!("=CHOOSE(1+MOD({},2),{},{})", a1(g), a1(g), a1(g)),
            58 => format!("={}=\"k1\"", a1(g)),
            59 => format!("=OR({}<>\"K1\",{}<>\"\")", a1(g), a1(g)),
            60 => format!("=LN({})+SQRT({})", a1(g), operand(g)),
            61 => format!("=IF(NOT({}={}),1,2)", a1(g), a1(g)),
            62 => format!("=LET(x,{},LET(y,x*2,y+x))", a1(g)),
            63 => format!(
                "=IF(AND({}<>\"\",{}>=0),{}^2,-{})",
                a1(g),
                a1(g),
                a1(g),
                a1(g)
            ),
            64 => format!("=ISNUMBER(MATCH({},{{1,5,10,2.5,0}},0))", a1(g)),
            65 => format!("=MATCH({}+1,{{1;5;10;3}},0)", a1(g)),
            66 => {
                let (c, r, h) = (g.next(COLS - 1), 1 + g.next(ROWS - 4), 1 + g.next(3));
                let rng = |c: u32, r: u32| {
                    format!(
                        "{}{}:{}{}",
                        (b'A' + c as u8) as char,
                        r,
                        (b'A' + c as u8 + 1) as char,
                        r + h
                    )
                };
                format!(
                    "=SUMPRODUCT({},{})",
                    rng(c, r),
                    rng(c, 1 + g.next(ROWS - 4))
                )
            }
            67 => {
                let c = g.next(COLS - 1);
                let (r, w) = (1 + g.next(ROWS - 2), (b'A' + c as u8) as char);
                format!(
                    "=SUMPRODUCT({w}{r}:{}{r},{w}{r}:{}{r})",
                    (w as u8 + 1) as char,
                    (w as u8 + 1) as char
                )
            }
            68 => format!(
                "=INDEX(A1:C{},{},{})",
                2 + g.next(ROWS - 2),
                1 + g.next(3),
                1 + g.next(4)
            ),
            69 => format!(
                "=INDEX($A$1:$C${0},{1},MOD({1},3)+1)",
                3 + g.next(ROWS - 3),
                1 + g.next(3)
            ),
            70 => format!("=INDEX(Sheet2!A1:C5,{},{})+1", operand(g), a1(g)),
            71 => format!(
                "=SUMPRODUCT(A{0}:B{0},B{0}:C{0},A{1}:B{1})",
                1 + g.next(ROWS - 4),
                1 + g.next(ROWS - 4)
            ),
            72 => format!("=IF(ISNUMBER(MATCH({},{{1,2,3}},0)),1,2)", a1(g)),
            73 => format!("=INDEX(A1:C5,2,2)*{}", operand(g)),

            74 => match g.next(4) {
                0 => format!("=INDEX(A1:C5,{},1)", a1(g)),
                1 => format!(
                    "=INDEX(B{}:B{},{})",
                    1 + g.next(4),
                    5 + g.next(9),
                    operand(g)
                ),
                2 => format!("=INDEX(A{0}:C{0},{1})*2", 1 + g.next(ROWS), operand(g)),
                _ => format!("=INDEX(A1:B3,{})+INDEX(C4:C4,{})", a1(g), operand(g)),
            },
            75 => format!("=IFS({}<3,\"a\",{}<6,\"b\",TRUE,\"c\")", a1(g), a1(g)),
            76 => format!("=SWITCH(MOD({},4),0,\"z\",1,\"o\",2,\"t\",\"d\")", a1(g)),
            77 => format!("=SWITCH({},1,\"x\",2,{},3,{})", a1(g), operand(g), a1(g)),
            78 => format!("=IF({}>{},\"yes\",\"no\")", a1(g), operand(g)),
            79 => format!("=CHOOSE({},\"x\",{},\"z\")", operand(g), a1(g)),
            80 => format!("=IFS({}>1,{},{}<1,{})", a1(g), a1(g), a1(g), operand(g)),
            81 => format!("=SWITCH({},1,2)", a1(g)),
            82 => format!("=IF({}>{},\"yes\",{})", a1(g), a1(g), a1(g)),
            83 => format!(
                "=IFS({}>3,{},{}>1,{}+1,TRUE,{})",
                a1(g),
                a1(g),
                a1(g),
                a1(g),
                operand(g)
            ),
            84 => format!(
                "=SWITCH({},{},{},{},{},0)",
                a1(g),
                a1(g),
                a1(g),
                operand(g),
                a1(g)
            ),

            85 | 86 => ERRS[g.next(ERRS.len() as u32) as usize].into(),
            87 => ["=LAMBDA(x,x)", "=NA()", "=SQRT(-1)", "=1/0"][g.next(4) as usize].into(),
            88 => format!(
                "={}{}{}",
                ERRS[g.next(ERRS.len() as u32) as usize],
                ["+", "-", "*", "/", "^"][g.next(5) as usize],
                a1(g)
            ),
            89 => format!(
                "=MOD({},{})+ROUND({},{})",
                operand(g),
                operand(g),
                a1(g),
                operand(g)
            ),
            90 => format!(
                "=IF({}>{},{},{})",
                a1(g),
                operand(g),
                operand(g),
                operand(g)
            ),
            91 => format!("=CHOOSE({},{},{})", 1 + g.next(2), operand(g), operand(g)),
            92 => format!("=-{}%+ABS({})", operand(g), operand(g)),
            93 => format!("=SQRT({})*LN({})", operand(g), operand(g)),
            94 => format!("={}/{}", a1(g), operand(g)),
            _ => format!("={}+{}", a1(g), operand(g)),
        }
    }

    const CMP: [&str; 6] = ["=", "<>", "<", "<=", ">", ">="];

    fn expr(g: &mut Rng) -> String {
        match g.next(4) {
            0 => format!("{}*{}", a1(g), operand(g)),
            1 => format!("{}-{}", a1(g), operand(g)),
            _ => a1(g),
        }
    }

    fn args(g: &mut Rng) -> String {
        let n = 1 + g.next(3);
        (0..n).map(|_| operand(g)).collect::<Vec<_>>().join(",")
    }

    struct Pair {
        wbs: [Workbook; 2],
        sheets: [xlcalc_core::address::SheetId; 2],
    }

    impl Pair {
        fn addr(&self, g: &mut Rng) -> CellAddr {
            CellAddr::new(self.sheets[g.next(2) as usize], g.next(ROWS), g.next(COLS))
        }

        fn step(&mut self, what: &str, op: impl Fn(&mut Workbook) -> String) {
            let outs: Vec<String> = self.wbs.iter_mut().map(&op).collect();
            assert_eq!(outs[0], outs[1], "report differs after {what}");
            assert_eq!(
                self.wbs[0].debug_chain(),
                self.wbs[1].debug_chain(),
                "chain differs after {what}"
            );
            for &s in &self.sheets {
                for r in 0..ROWS + 6 {
                    for c in 0..COLS + 1 {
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

    fn scenario(seed: u64) -> u64 {
        let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0xfa57);
        let mk = |fast: bool| {
            let mut wb = Workbook::new();
            wb.add_sheet("Sheet2").unwrap();
            wb.settings_edit(|e| e.options().no_fast_scalar = !fast);
            wb
        };
        let (a, b) = (mk(true), mk(false));
        let sheets = [a.book().model.sheet_at(0).id, a.book().model.sheet_at(1).id];
        let mut p = Pair {
            wbs: [a, b],
            sheets,
        };
        let mode = if seed.is_multiple_of(4) {
            CalcMode::Manual
        } else {
            CalcMode::Automatic
        };
        if seed % 3 == 1 {
            p.wbs
                .iter_mut()
                .for_each(|w| w.settings_edit(|e| e.set_multi_threaded(false)));
        }
        p.wbs.iter_mut().for_each(|w| {
            w.set_mode(mode);
        });
        for _ in 0..30 + g.next(120) {
            let at = p.addr(&mut g);
            let text = input(&mut g);
            p.step(&format!("enter {at:?} {text}"), |w| {
                w.set_input(at, &text)
                    .map(|r| report(&r))
                    .unwrap_or_default()
            });
        }
        for _ in 0..30 {
            let at = p.addr(&mut g);
            match g.next(8) {
                0..=2 => {
                    let v = [0.0, 1.0, 0.1, 0.3, -2.0, 1e300, 1e-300][g.next(7) as usize];
                    p.step(&format!("value {at:?} {v}"), |w| {
                        report(&w.set_value(at, Value::Number(v)))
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
                6 => p.step("full", |w| report(&w.full_recalc())),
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
        p.wbs[0].book().calc.stats.fast_hits
    }

    #[test]
    fn circular_tangle_is_not_explored_per_path() {
        let steps: [(usize, u32, u32, &str); 27] = [
            (0, 13, 2, "=\"Text\"<>B5"),
            (0, 6, 1, "=TEXT(A4,\"0.00;;@\")&TEXT(-A4,\"General\")"),
            (0, 1, 2, "=B2+RAND()*0"),
            (0, 3, 0, "=IF(A17=\"text\",C20,A5+1)"),
            (0, 12, 1, "=B14-Sheet2!C1"),
            (0, 3, 2, "=INDEX(A1:C5,2,2)*Sheet2!B16"),
            (0, 19, 2, "=+C3*B1%"),
            (0, 3, 1, "=INDEX(Sheet2!A1:C5,A12,C19)+1"),
            (0, 11, 0, "=IFS(B3>3,A15,A19>1,A6+1,TRUE,Sheet2!A1)"),
            (0, 10, 2, "=IF(B1>B7,B20&\"\",1)"),
            (0, 4, 0, "=-(B18-B13)"),
            (0, 4, 1, "=INDEX(A1:C5,2,2)*C19"),
            (0, 1, 1, "=(A8+B15)*-1"),
            (0, 10, 0, "=OR(A16<>\"K1\",B10<>\"\")"),
            (0, 2, 0, "=B5%"),
            (0, 19, 1, "=SUMPRODUCT(A3:C7,C10:C14,A10:B12)"),
            (0, 1, 0, "=\"a\"&TEXT(B17,\"#,##0\")&\"-\"&TEXT(A11,\"0%\")"),
            (0, 0, 2, "=IFS(B7<3,\"a\",B1<6,\"b\",TRUE,\"c\")"),
            (0, 5, 0, "=A2^0.1"),
            (0, 0, 0, "=TEXT(A6,\"0.00\")&\"x\""),
            (0, 13, 1, "=TEXT(B1,\"yyyy-mm-dd\")"),
            (0, 0, 1, "=SUM(B6:C14)"),
            (0, 15, 0, "=B7"),
            (0, 17, 1, "=IFS(A8>3,B2,B7>1,A20+1,TRUE,C18)"),
            (0, 2, 1, "=CHOOSE(1+MOD(B1,2),C16,B13)"),
            (0, 7, 0, "=TEXT(B3,\"0.00\")&\"x\""),
            (
                0,
                5,
                2,
                "=IF(AND(A6>-1,OR(A11=Sheet2!A20,C13<>\"text\")),C15,0.1)",
            ),
        ];
        let mut wb = Workbook::new();
        wb.add_sheet("Sheet2").unwrap();
        wb.settings_edit(|e| e.options().no_fast_scalar = true);
        let sheets = [
            wb.book().model.sheet_at(0).id,
            wb.book().model.sheet_at(1).id,
        ];
        let mut worst = 0;
        for (s, r, c, t) in steps {
            let rep = wb.set_input(CellAddr::new(sheets[s], r, c), t).unwrap();
            worst = worst.max(rep.evaluations);
        }
        assert!(worst < 20_000, "{worst} evaluations for one entry");
    }

    #[test]
    fn index_over_dirty_ranges_matches_the_interpreter() {
        for (seed, threads) in (1u64..=8).map(|k| (k, k % 4 < 2)) {
            let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x1d3);
            let mk = |fast: bool| {
                let mut wb = Workbook::new();
                wb.add_sheet("Sheet2").unwrap();
                wb.settings_edit(|e| {
                    e.options().no_fast_scalar = !fast;
                    e.set_multi_threaded(threads);
                });
                wb
            };
            let (a, b) = (mk(true), mk(false));
            let sheets = [a.book().model.sheet_at(0).id, a.book().model.sheet_at(1).id];
            let mut p = Pair {
                wbs: [a, b],
                sheets,
            };
            let s = sheets[0];
            p.step("name", |w| {
                format!(
                    "{:?}",
                    w.define_name("Rng", "=Sheet1!$A$1:$A$12", None).is_ok()
                )
            });

            let enter_readers = |p: &mut Pair, g: &mut Rng| {
                for r in 0..ROWS {
                    let k = 1 + g.next(12);
                    let text = match g.next(4) {
                        0 => format!("=INDEX(A1:A12,{k})*2"),
                        1 => format!("=INDEX(Rng,{k})+B{}", 1 + g.next(ROWS)),
                        2 => format!("=INDEX($A$1:$B$12,{k},{})-1", 1 + g.next(2)),
                        _ => format!("=INDEX(Rng,{k})*INDEX(Rng,{})", 1 + g.next(12)),
                    };
                    let at = CellAddr::new(s, r, 2);
                    p.step(&format!("enter {at:?} {text}"), |w| {
                        w.set_input(at, &text)
                            .map(|r| report(&r))
                            .unwrap_or_default()
                    });
                }
            };
            let enter_cells = |p: &mut Pair, g: &mut Rng| {
                for r in 0..12 {
                    let text = match g.next(3) {
                        0 => format!("{}", g.next(9)),
                        1 if r > 0 => format!("=A{r}+1"),
                        _ => format!("=B{}*3", r + 1),
                    };
                    let at = CellAddr::new(s, r, 0);
                    p.step(&format!("enter {at:?} {text}"), |w| {
                        w.set_input(at, &text)
                            .map(|r| report(&r))
                            .unwrap_or_default()
                    });
                }
            };
            if seed % 2 == 0 {
                enter_readers(&mut p, &mut g);
                enter_cells(&mut p, &mut g);
            } else {
                enter_cells(&mut p, &mut g);
                enter_readers(&mut p, &mut g);
            }
            for _ in 0..25 {
                let at = CellAddr::new(s, g.next(12), g.next(2));
                match g.next(4) {
                    0 => p.step("full", |w| report(&w.full_recalc())),
                    1 => {
                        let text = format!("=A{}+{}", 1 + g.next(12), g.next(5));
                        p.step(&format!("input {at:?} {text}"), |w| {
                            w.set_input(at, &text)
                                .map(|r| report(&r))
                                .unwrap_or_default()
                        });
                    }
                    _ => {
                        let v = f64::from(g.next(20));
                        p.step(&format!("value {at:?} {v}"), |w| {
                            report(&w.set_value(at, Value::Number(v)))
                        });
                    }
                }
            }
            p.step("final", |w| report(&w.full_recalc()));
        }
    }

    #[test]
    fn fast_scalar_path_matches_the_interpreter() {
        let hits: u64 = (0..300).map(scenario).sum();
        assert!(hits > 5000, "fast path hit only {hits} times");
    }

    #[test]
    fn widened_shapes_take_the_fast_path() {
        let shapes = [
            "=IF(AND(A1>5,OR(B1<500,C1<>\"k1\")),A1-B1,0)",
            "=CHOOSE(MOD(A1,3)+1,A1,B1,E1)",
            "=LET(x,A1*2,y,B1+1,x*y+x)",
            "=ROUND(SQRT(A1)*LN(B1+1),2)+MOD(A1,7)",
            "=NOT(C1=\"k1\")",
            "=ISNUMBER(MATCH(B1,{1,5,7},0))",
            "=IFS(A1<1000,\"a\",A1<50000,\"b\",TRUE,\"c\")",
            "=SWITCH(MOD(B1,4),0,\"z\",1,\"o\",2,\"t\",\"d\")",
            "=SUMPRODUCT(A1:B1,A1:B1)",
            "=INDEX($A$1:$F$40,1,MOD(A1,6)+1)",
        ];
        for f in shapes {
            let mut wb = Workbook::new();
            let s = wb.book().model.sheet_at(0).id;
            for (c, v) in ["12", "7", "k2", "", "3"].iter().enumerate() {
                wb.set_input(CellAddr::new(s, 0, c as u32), v).unwrap();
            }
            let before = wb.book().calc.stats.fast_hits;
            wb.set_input(CellAddr::new(s, 0, 7), f).unwrap();
            wb.full_recalc();
            let hits = wb.book().calc.stats.fast_hits - before;
            assert!(hits > 0, "{f} did not take the fast path");
        }
    }

    #[test]
    fn fast_scalar_path_matches_in_the_parallel_phase() {
        let n = 3000u32;
        let mut par = 0;
        let shapes = [
            "=A{r}+B{r}*2",
            "=IF(A{r}>B{r},A{r},B{r})",
            "=ROUND(A{r}*1.1,1)",
            "=MAX(A{r},B{r},1)",
            "=-A{r}%",
            "=(A{r}+B{r})*C{r}",
            "=SUM(A{r},B{r})",
            "=A{r}+Sheet2!A{r}",
            "=ABS(A{r}-B{r})",
            "=N(A{r})+1",
            "=A{r}>B{r}",
            "=TEXT(A{r},\"0.00\")&\"x\"",
            "=TEXT(A{r}/3+B{r},\"0.000\")",
            "=IF(AND(A{r}>1,OR(B{r}<2,C{r}<>\"text\")),A{r}-B{r},0)",
            "=CHOOSE(MOD(A{r},3)+1,A{r},B{r},C{r})",
            "=LET(x,A{r}*2,y,B{r}+1,x*y+x)",
            "=ROUND(SQRT(A{r})*LN(B{r}+1),2)+MOD(A{r},7)",
            "=IF(A{r}>B{r},A{r},D{r1})",
            "=ISNUMBER(MATCH(B{r},{1,5,10,50},0))",
            "=IFS(A{r}<3,\"a\",A{r}<6,\"b\",TRUE,\"c\")",
            "=SWITCH(MOD(B{r},4),0,\"z\",1,\"o\",2,\"t\",\"d\")",
            "=SWITCH(A{r},1,D{r1},2,3,B{r})",
            "=IFS(A{r}>3,D{r1},TRUE,A{r})",
            "=SUMPRODUCT(A{r}:B{r},A{r}:B{r})",
            "=INDEX($A$1:$C$40,MOD(ROW(),3)+1,2)+A{r}",
            "=INDEX($A$1:$C$40,2,MOD(A{r},3)+1)",
            "=CHOOSE(1+MOD(A{r},2),A{r},D{r1}+1)",
        ];
        let vals = ["0.1", "-3", "text", "TRUE", "", "2.675", "=1/0"];
        for seed in 0..3u64 {
            let mut g = Rng(seed + 77);
            let mk = |fast: bool| {
                let mut wb = Workbook::new();
                wb.add_sheet("Sheet2").unwrap();
                wb.settings_edit(|e| e.options().no_fast_scalar = !fast);
                wb.settings_edit(|e| e.set_threads(0));
                wb.set_mode(CalcMode::Manual);
                wb
            };
            let mut wbs = [mk(true), mk(false)];
            let sheets = [
                wbs[0].book().model.sheet_at(0).id,
                wbs[0].book().model.sheet_at(1).id,
            ];
            let put = |wbs: &mut [Workbook; 2], at: CellAddr, t: &str| {
                for w in wbs.iter_mut() {
                    w.set_input(at, t).unwrap();
                }
            };
            let check = |wbs: &[Workbook; 2], what: &str| {
                for &s in &sheets {
                    for r in 0..n {
                        for c in 0..5 {
                            let at = CellAddr::new(s, r, c);
                            let (x, y) = (wbs[0].book().value(at), wbs[1].book().value(at));
                            let same = match (&x, &y) {
                                (Value::Number(p), Value::Number(q)) => p.to_bits() == q.to_bits(),
                                _ => format!("{x:?}") == format!("{y:?}"),
                            };
                            assert!(same, "{at:?}: {x:?} vs {y:?} after {what}");
                        }
                    }
                }
            };
            let pick = |g: &mut Rng, v: &[&'static str]| v[g.next(v.len() as u32) as usize];
            for r in 0..n {
                for (s, c) in [(0, 0u32), (0, 1), (0, 2), (1, 0)] {
                    let v = if g.next(8) > 0 {
                        format!("{}", g.next(9))
                    } else {
                        pick(&mut g, &vals).to_string()
                    };
                    put(&mut wbs, CellAddr::new(sheets[s], r, c), &v);
                }
                let f = pick(&mut g, &shapes)
                    .replace("{r1}", &(r + 2).to_string())
                    .replace("{r}", &(r + 1).to_string());
                put(&mut wbs, CellAddr::new(sheets[0], r, 3), &f);
                put(
                    &mut wbs,
                    CellAddr::new(sheets[0], r, 4),
                    &format!("=D{}*2+1", r + 1),
                );
            }
            for w in wbs.iter_mut() {
                w.full_recalc();
            }
            check(&wbs, "full");
            for round in 0..4 {
                for _ in 0..400 {
                    let at = CellAddr::new(sheets[g.next(2) as usize], g.next(n), g.next(3));
                    let v = if g.next(4) > 0 {
                        format!("{}", g.next(9))
                    } else {
                        pick(&mut g, &vals).to_string()
                    };
                    put(&mut wbs, at, &v);
                }
                let reps: Vec<String> = wbs.iter_mut().map(|w| report(&w.recalc())).collect();
                assert_eq!(reps[0], reps[1], "report differs in round {round}");
                check(&wbs, &format!("recalc {round}"));
            }
            par += wbs[0].book().calc.stats.par_hits;
        }
        assert!(
            par > 1000,
            "parallel phase took the fast path only {par} times"
        );
    }

    #[test]
    fn volatile_recalc_matches_the_interpreter() {
        for (n, threads, mode) in [
            (30u32, true, CalcMode::Automatic),
            (30, false, CalcMode::Automatic),
            (3000, true, CalcMode::Automatic),
            (3000, false, CalcMode::Automatic),
            (3000, true, CalcMode::Manual),
        ] {
            let mk = |fast: bool| {
                let mut wb = Workbook::new();
                wb.settings_edit(|e| e.options().no_fast_scalar = !fast);
                wb.seed_random(7);
                wb.settings_edit(|e| e.set_multi_threaded(threads));
                wb.set_mode(CalcMode::Manual);
                wb.define_name_active("vr", "=RAND()", None).unwrap();
                let s = wb.book().model.sheet_at(0).id;
                for r in 0..n {
                    let at = |c: u32| CellAddr::new(s, r, c);
                    wb.set_value(at(0), Value::Number(r as f64));
                    for (c, f) in [
                        (1, "=RAND()".to_string()),
                        (2, format!("=B{0}+A{0}", r + 1)),
                        (3, "=RAND()*2".to_string()),
                        (4, "=(RAND())".to_string()),
                        (5, format!("=vr+A{}", r + 1)),
                        (6, format!("=C{}*2", r + 1)),
                    ] {
                        wb.set_input(at(c), &f).unwrap();
                    }
                }
                let cell = |c: u32, r: u32| CellAddr::new(s, r, c);
                for (r, f) in [
                    format!("=SUM(C1:C{n})"),
                    format!("=SUM(OFFSET(A1,0,0,{n},1))"),
                    format!("=SUM(INDIRECT(\"A1:A{n}\"))"),
                    format!("=SUM(G1:G{n})"),
                ]
                .into_iter()
                .enumerate()
                {
                    wb.set_input(cell(8, r as u32), &f).unwrap();
                }
                wb.full_recalc();
                wb.set_mode(mode);
                wb
            };
            let mut wbs = [mk(true), mk(false)];
            let s = wbs[0].book().model.sheet_at(0).id;
            let check = |wbs: &[Workbook; 2], what: &str| {
                for r in 0..n {
                    for c in 0..9 {
                        let at = CellAddr::new(s, r, c);
                        let (x, y) = (wbs[0].book().value(at), wbs[1].book().value(at));
                        let same = match (&x, &y) {
                            (Value::Number(p), Value::Number(q)) => p.to_bits() == q.to_bits(),
                            _ => format!("{x:?}") == format!("{y:?}"),
                        };
                        assert!(same, "n={n} {at:?}: {x:?} vs {y:?} after {what}");
                    }
                }
                assert_eq!(
                    wbs[0].debug_chain(),
                    wbs[1].debug_chain(),
                    "n={n} chain after {what}"
                );
            };
            check(&wbs, "setup");
            for round in 0..6u32 {
                let reports: Vec<String> = wbs
                    .iter_mut()
                    .map(|w| {
                        let at = CellAddr::new(s, n + 5, 12);
                        w.set_value(at, Value::Number(round as f64));
                        if round == 3 {
                            w.set_value(CellAddr::new(s, 2, 0), Value::Number(-1.0));
                        }
                        if round == 4 {
                            w.set_input(CellAddr::new(s, 3, 1), "=RAND()+1").unwrap();
                        }
                        let rep = if round == 5 {
                            w.full_recalc()
                        } else {
                            w.recalc()
                        };
                        report(&rep)
                    })
                    .collect();
                assert_eq!(reports[0], reports[1], "n={n} report round {round}");
                check(&wbs, &format!("round {round}"));
            }
        }
    }

    #[test]
    fn scalar_call_lane_matches_the_interpreter() {
        use xlcalc_calc::calc_fast::{args_lane_fn, scalar_call, scalar_lane_fn};
        use xlcalc_calc::eval::{eval_formula, EvalCtx};
        use xlcalc_calc::functions::textfmt::FormatCache;
        use xlcalc_core::XlError;
        let long = |n: usize| "x".repeat(n);
        let mut cells: Vec<Value> = [
            0.0,
            -0.0,
            1.0,
            -1.0,
            0.5,
            2.5,
            -2.5,
            3.7,
            1e-7,
            0.1 + 0.2,
            1.0 / 3.0,
            123456789.123,
            1e15,
            9.999_999_999_999_99e307,
            -1e308,
            5e-324,
            9007199254740992.0,
            4294967296.0,
            45000.0,
            2958465.0,
            255.0,
            256.0,
            65536.0,
            -45000.5,
        ]
        .into_iter()
        .map(Value::Number)
        .collect();
        for t in [
            "".to_string(),
            "a".into(),
            "abc".into(),
            "Hello World".into(),
            "  spaced  out ".into(),
            "12".into(),
            "1e3".into(),
            "-3.5".into(),
            "TRUE".into(),
            "1/2/2020".into(),
            "h\u{e9}llo".into(),
            "\u{65e5}\u{672c}\u{8a9e}".into(),
            "\u{1f600}x\u{1f600}".into(),
            "k".into(),
            long(255),
            long(256),
            long(300),
        ] {
            cells.push(Value::from(t.as_str()));
        }
        cells.extend([Value::Bool(true), Value::Bool(false)]);
        for e in [
            XlError::DIV0,
            XlError::NA,
            XlError::VALUE,
            XlError::NUM,
            XlError::REF,
            XlError::NAME,
            XlError::NULL,
        ] {
            cells.push(Value::Error(e));
        }
        cells.push(Value::Blank);
        let lits = [
            "0",
            "1",
            "2.5",
            "1E+300",
            "\"\"",
            "\"abc\"",
            "\"h\u{e9}llo\"",
            "TRUE",
            "FALSE",
            "#N/A",
            "#DIV/0!",
        ];
        let col = |c: u32| (b'A' + c as u8) as char;
        let mut g = Rng(72);
        let (mut hits, mut tried, mut fns, mut afns) = (0u64, 0u64, 0u32, 0u32);
        let (mut a_hits, mut a_tried, mut omitted, mut other) = (0u64, 0u64, 0u64, 0u64);
        for id in 0..xlcalc_formula::meta::count() as xlcalc_formula::meta::FuncId {
            let operands = args_lane_fn(id);
            if !scalar_lane_fn(id) && !operands {
                continue;
            }
            fns += 1;
            afns += operands as u32;
            let meta = xlcalc_formula::meta::of(id);

            assert!(
                !xlcalc_formula::meta::returns_array(meta.name)
                    || xlcalc_calc::calc_fast::ARRAY_FOR_ARRAY_OPERAND.contains(&meta.name),
                "{} can return an array",
                meta.name
            );
            let mut wb = Workbook::new();
            wb.set_mode(CalcMode::Manual);
            wb.add_sheet("Sheet2").unwrap();
            let s = wb.book().model.sheet_at(0).id;
            let s2 = wb.book().model.sheet_at(1).id;
            let at = |r: u32, c: u32| CellAddr::new(s, r, c);
            let mut row = 0u32;
            let mut formulas: Vec<(CellAddr, String)> = Vec::new();
            let hi = usize::from(meta.max_args).min(4);
            for k in usize::from(meta.min_args)..=hi {
                let rows = if k == 0 { 0 } else { 90 + cells.len() as u32 };
                for i in 0..rows {
                    let r = row;
                    row += 1;

                    let via_formula = r % 4 == 3;
                    for j in 0..k as u32 {
                        let v = if j == 0 && (i as usize) < cells.len() {
                            cells[i as usize].clone()
                        } else {
                            cells[g.next(cells.len() as u32) as usize].clone()
                        };
                        if !matches!(v, Value::Blank) {
                            wb.set_value(at(r, j), v.clone());
                            wb.set_value(CellAddr::new(s2, r, j), v);
                        }
                        if via_formula {
                            wb.set_input(at(r, 7 + j), &format!("={}{}", col(j), r + 1))
                                .unwrap();
                        }
                    }
                    let lit_at = (i % 3 == 1).then(|| g.next(k as u32));

                    let gap_at = (i % 5 == 2).then(|| g.next(k as u32));
                    let other_at = (i % 7 == 4).then(|| g.next(k as u32));
                    let args: Vec<String> = (0..k as u32)
                        .map(|j| {
                            if Some(j) == lit_at {
                                lits[g.next(lits.len() as u32) as usize].to_string()
                            } else if Some(j) == gap_at {
                                String::new()
                            } else if Some(j) == other_at {
                                format!("Sheet2!{}{}", col(j), r + 1)
                            } else if via_formula {
                                format!("{}{}", col(7 + j), r + 1)
                            } else {
                                format!("{}{}", col(j), r + 1)
                            }
                        })
                        .collect();
                    let text = format!("={}({})", meta.name, args.join(","));
                    formulas.push((at(r, 13), text));
                }
            }
            for (a, t) in &formulas {
                let _ = wb.set_input(*a, t);
            }
            wb.full_recalc();
            let book = wb.book();
            for (a, t) in &formulas {
                let Some(fid) = book.model.formula_at(*a) else {
                    continue;
                };
                tried += 1;
                let f = book.model.formula(fid);
                a_tried += operands as u64;

                let mut ctx = EvalCtx::for_formula(book, f.addr, fid);
                let whole = eval_formula(&mut ctx, &f.formula.root);
                assert!(
                    !matches!(whole, Value::Array(_)),
                    "{t}: a lane function returned an array"
                );
                let Some(lane) = scalar_call(book, fid, None) else {
                    continue;
                };
                hits += 1;
                a_hits += operands as u64;
                omitted += (t.contains(",,") || t.contains("(,") || t.contains(",)")) as u64;
                other += t.contains("Sheet2!") as u64;
                let mut ctx = EvalCtx::for_formula(book, f.addr, fid);
                let interp = eval_formula(&mut ctx, &f.formula.root);
                assert!(ctx.interrupt.is_none(), "{t}: interpreter interrupted");
                assert!(
                    lane.same_as(&interp),
                    "{t}: lane {lane:?}, interpreter {interp:?}"
                );
                let mut cache = FormatCache::default();
                let par = scalar_call(book, fid, Some(&mut cache));
                let mut ctx = EvalCtx::for_formula(book, f.addr, fid);
                ctx.parallel = true;
                ctx.formats = Some(FormatCache::default());
                let interp = eval_formula(&mut ctx, &f.formula.root);
                if let Some(par) = par {
                    assert!(
                        par.same_as(&interp),
                        "{t} (parallel): lane {par:?}, interpreter {interp:?}"
                    );
                } else {
                    assert!(ctx.observed.needs_serial, "{t}: parallel lane refused");
                }
            }
        }

        let mut wb = Workbook::new();
        let s = wb.book().model.sheet_at(0).id;
        for (c, v) in [10.0, 0.5, 3.0].into_iter().enumerate() {
            wb.set_value(CellAddr::new(s, 0, c as u32), Value::Number(v));
        }
        let shapes = [
            "=BINOM.DIST.RANGE(A1,B1,C1,D1)",
            "=BINOM.DIST.RANGE(A1,B1,C1)",
            "=BETADIST(B1,C1,C1,D1)",
        ];
        for (i, t) in shapes.iter().enumerate() {
            let a = CellAddr::new(s, 2 + i as u32, 0);
            wb.set_input(a, t).unwrap();
            let book = wb.book();
            let fid = book.model.formula_at(a).unwrap();
            let f = book.model.formula(fid);
            let lane = scalar_call(book, fid, None).expect(t);
            let mut ctx = EvalCtx::for_formula(book, f.addr, fid);
            let interp = eval_formula(&mut ctx, &f.formula.root);
            assert!(
                lane.same_as(&interp),
                "{t}: lane {lane:?}, interpreter {interp:?}"
            );
        }
        eprintln!(
            "scalar lane: {fns} functions ({afns} Imp::Args), {tried} formulas, {hits} taken ({a_hits} of {a_tried} Imp::Args; {omitted} with an omitted argument, {other} with another sheet)"
        );
        assert!(fns > 50, "only {fns} functions qualify");
        assert!(hits * 2 > tried, "lane took only {hits} of {tried}");
        assert!(
            a_hits * 2 > a_tried,
            "lane took only {a_hits} of {a_tried} Imp::Args calls"
        );
        assert!(
            omitted > 1000 && other > 1000,
            "{omitted} omitted, {other} other sheet"
        );
    }

    fn nested(g: &mut Rng, depth: u32, refs: &[String], areas: &[String]) -> String {
        const FNS: &[(&str, u32)] = &[
            ("LEFT", 2),
            ("RIGHT", 1),
            ("MID", 3),
            ("LEN", 1),
            ("UPPER", 1),
            ("LOWER", 1),
            ("TRIM", 1),
            ("PROPER", 1),
            ("CLEAN", 1),
            ("CHAR", 1),
            ("CODE", 1),
            ("CONCATENATE", 2),
            ("CONCATENATE", 3),
            ("CONCATENATE", 6),
            ("FIND", 2),
            ("SEARCH", 2),
            ("SEARCH", 3),
            ("SUBSTITUTE", 3),
            ("REPT", 2),
            ("EXACT", 2),
            ("VALUE", 1),
            ("TEXT", 2),
            ("DATE", 3),
            ("YEAR", 1),
            ("MONTH", 1),
            ("DAY", 1),
            ("WEEKDAY", 1),
            ("MOD", 2),
            ("ABS", 1),
            ("ROUND", 2),
            ("INT", 1),
            ("SQRT", 1),
            ("NOT", 1),
            ("ISTEXT", 1),
            ("T", 1),
            ("SIGN", 1),
            ("POWER", 2),
            ("DOLLAR", 2),
            ("FIXED", 2),
            ("LN", 1),
            ("TRUE", 0),
            ("FIXED", 1),
            ("FIXED", 3),
            ("TEXTBEFORE", 2),
            ("TEXTBEFORE", 3),
            ("TEXTAFTER", 2),
            ("TEXTAFTER", 4),
            ("NUMBERVALUE", 3),
            ("SUM", 2),
            ("MAX", 3),
            ("AND", 2),
            ("CONCAT", 2),
            ("EDATE", 2),
            ("DEC2HEX", 1),
            ("CEILING.MATH", 2),
        ];
        const LITS: &[&str] = &[
            "0",
            "1",
            "2",
            "3",
            "-1",
            "2.5",
            "65",
            "1E+300",
            "\"\"",
            "\"a\"",
            "\"k\"",
            "\"1\"",
            "\"0.0%\"",
            "\"yyyy-mm-dd\"",
            "\"#,##0.00\"",
            "\"h\u{e9}llo\"",
            "TRUE",
            "FALSE",
            "#N/A",
            "#DIV/0!",
            "#VALUE!",
        ];
        let leaf = |g: &mut Rng| {
            if g.next(3) == 0 {
                LITS[g.next(LITS.len() as u32) as usize].to_string()
            } else {
                refs[g.next(refs.len() as u32) as usize].clone()
            }
        };
        if depth == 0 {
            return leaf(g);
        }
        let sub = |g: &mut Rng| {
            let d = depth - 1 - g.next(2).min(depth - 1);
            nested(g, d, refs, areas)
        };
        if !areas.is_empty() && g.next(6) == 0 {
            let mut area = || areas[g.next(areas.len() as u32) as usize].clone();
            let (a, b) = (area(), area());
            let x = sub(g);
            return match g.next(18) {
                0 => format!("NPV({x},{a})"),
                1 => format!("NPV(0.08,{a},{x},{b})"),
                2 => format!("XNPV(0.08,{a},{b})"),

                3 if g.next(2) == 0 => format!("IRR({a})"),
                3 => format!("IRR({a},{x})"),
                4 if g.next(2) == 0 => format!("MIRR({a},0.1,0.12)"),
                4 => format!("MIRR({a},{x},0.12)"),
                5 => format!("SUM({a},{x})"),
                6 => format!("AVERAGE({a})"),
                7 => format!("MAX({a},{b})"),
                8 => format!("COUNT({a})+COUNTA({b})"),
                9 => format!("TEXTJOIN(\",\",TRUE,{a})"),
                10 => format!("TEXTJOIN(\"-\",FALSE,{a},{x},{b})"),
                11 => format!("MATCH({x},{a},{})", g.next(3) as i32 - 1),
                13 => {
                    let range_lookup = ["", ",TRUE", ",FALSE", ",0", ",1"][g.next(5) as usize];
                    format!("VLOOKUP({x},{a},{}{range_lookup})", 1 + g.next(3))
                }
                14 => {
                    let range_lookup = ["", ",TRUE", ",FALSE"][g.next(3) as usize];
                    format!("HLOOKUP({x},{a},{}{range_lookup})", 1 + g.next(3))
                }
                15 => format!("VLOOKUP({x},{a},{x})"),
                16 => format!("INDEX({a},{},{})", 1 + g.next(3), 1 + g.next(4)),
                12 => format!("CONCAT({a},{x})"),
                _ => format!("LARGE({a},{})", 1 + g.next(3)),
            };
        }
        match g.next(16) {
            0 | 1 => leaf(g),
            2 => {
                let ops = ["&", "+", "-", "*", "/", "^", "=", "<>", "<", ">=", "&"];
                let op = ops[g.next(ops.len() as u32) as usize];
                let (a, b) = (sub(g), sub(g));
                format!("{a}{op}{b}")
            }
            3 => {
                let a = sub(g);
                match g.next(4) {
                    0 => format!("-{a}"),
                    1 => format!("+{a}"),
                    2 => format!("({a})%"),
                    _ => format!("({a})"),
                }
            }
            4 => {
                let (c, t) = (sub(g), sub(g));
                if g.next(3) == 0 {
                    format!("IF({c},{t})")
                } else {
                    let f = sub(g);
                    format!("IF({c},{t},{f})")
                }
            }
            5 => {
                let name = if g.next(3) == 0 { "IFNA" } else { "IFERROR" };
                let (a, b) = (sub(g), sub(g));
                format!("{name}({a},{b})")
            }
            6 => {
                let n = 1 + g.next(3);
                let i = if g.next(2) == 0 {
                    format!("{}", g.next(n + 2))
                } else {
                    sub(g)
                };
                let rest: Vec<String> = (0..n).map(|_| sub(g)).collect();
                format!("CHOOSE({i},{})", rest.join(","))
            }
            _ => {
                let (name, k) = FNS[g.next(FNS.len() as u32) as usize];

                let args: Vec<String> = (0..k)
                    .map(|_| {
                        if g.next(10) == 0 {
                            String::new()
                        } else {
                            sub(g)
                        }
                    })
                    .collect();
                format!("{name}({})", args.join(","))
            }
        }
    }

    #[test]
    fn nested_scalar_programs_match_the_interpreter() {
        use xlcalc_calc::calc_fast::scalar_program;
        use xlcalc_calc::eval::{eval_formula, EvalCtx};
        use xlcalc_calc::functions::textfmt::FormatCache;
        use xlcalc_core::XlError;
        let strict = |x: &Value, y: &Value| {
            x.same_as(y)
                && match (x, y) {
                    (Value::Text(a), Value::Text(b)) => {
                        xlcalc_core::is_cell_empty(a) == xlcalc_core::is_cell_empty(b)
                    }
                    _ => true,
                }
        };
        let mut pool: Vec<Value> = [
            0.0, -0.0, 1.0, 2.0, 3.0, -1.0, 0.5, 2.5, 65.0, 97.0, 45000.0, 45000.75, 1e-7, 1e15,
            -1e308, 5e-324, 2958465.0, 300.0,
        ]
        .into_iter()
        .map(Value::Number)
        .collect();
        for t in [
            "",
            "a",
            "abc",
            "Hello World",
            "  spaced  out ",
            "12",
            "1e3",
            "-3.5",
            "TRUE",
            "1/2/2020",
            "k1",
            "Key",
            "h\u{e9}llo",
            "\u{65e5}\u{672c}",
            "\u{1f600}x",
            "50%",
        ] {
            pool.push(Value::from(t));
        }
        pool.push(Value::from("x".repeat(200).as_str()));
        pool.push(Value::from("y".repeat(256).as_str()));
        pool.extend([Value::Bool(true), Value::Bool(false)]);
        pool.extend([XlError::DIV0, XlError::NA, XlError::VALUE].map(Value::Error));
        pool.extend([Value::Blank, Value::Blank, Value::Blank]);
        const ROWS: u32 = 60;
        const FORMS: u32 = 8;
        let (mut tried, mut hits, mut branchy) = (0u64, 0u64, 0u64);
        let (mut new_hits, mut gaps, mut other) = (0u64, 0u64, 0u64);
        let (mut area_tried, mut area_hits) = (0u64, 0u64);
        const ARGS_FNS: &[&str] = &[
            "FIXED(",
            "TEXTBEFORE(",
            "TEXTAFTER(",
            "SUM(",
            "MAX(",
            "AND(",
            "CONCAT(",
            "EDATE(",
            "DEC2HEX(",
            "CEILING.MATH(",
        ];
        for seed in 0..12u64 {
            let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x73);
            let threads = seed % 3 != 2;
            let mk = |fast: bool| {
                let mut wb = Workbook::new();
                wb.settings_edit(|e| e.options().no_fast_scalar = !fast);
                wb.settings_edit(|e| e.set_multi_threaded(threads));
                wb.set_mode(CalcMode::Manual);
                wb
            };
            let mut wbs = [mk(true), mk(false)];
            for wb in wbs.iter_mut() {
                wb.add_sheet("Sheet2").unwrap();
            }
            let s = wbs[0].book().model.sheet_at(0).id;
            let s2 = wbs[0].book().model.sheet_at(1).id;
            let at = |r: u32, c: u32| CellAddr::new(s, r, c);
            let col = |c: u32| (b'A' + c as u8) as char;

            let mut inputs: Vec<(CellAddr, String)> = Vec::new();
            let mut values: Vec<(CellAddr, Value)> = Vec::new();
            for r in 0..ROWS {
                for c in 0..4 {
                    values.push((at(r, c), pool[g.next(pool.len() as u32) as usize].clone()));
                    let v = pool[g.next(pool.len() as u32) as usize].clone();
                    values.push((CellAddr::new(s2, r, c), v));
                }
                for c in 5..7 {
                    inputs.push((at(r, c), format!("={}{}", col(g.next(4)), r + 1)));
                }
            }
            let mut forms: Vec<CellAddr> = Vec::new();
            for r in 0..ROWS {
                for k in 0..FORMS {
                    let mut refs: Vec<String> = (0..4)
                        .map(|c| format!("{}{}", col(c), r + 1))
                        .chain((5..7).map(|c| format!("{}{}", col(c), r + 1)))
                        .chain((0..2).map(|c| format!("Sheet2!{}{}", col(c), r + 1)))
                        .collect();
                    if r > 0 {
                        refs.push(format!("{}{}", col(8 + g.next(FORMS)), g.next(r) + 1));
                    }
                    if k > 0 {
                        refs.push(format!("{}{}", col(8 + g.next(k)), r + 1));
                    }

                    let (lo, hi) = (
                        r.saturating_sub(g.next(4)) + 1,
                        (r + 2 + g.next(4)).min(ROWS),
                    );
                    let mut areas = vec![
                        format!("A{0}:D{0}", r + 1),
                        format!("B{0}:C{0}", r + 1),
                        format!("A{lo}:A{hi}"),
                        format!("A{lo}:D{hi}"),
                        format!("F{lo}:G{hi}"),
                        format!("Sheet2!A{lo}:B{hi}"),
                    ];
                    if r > 0 {
                        let c = col(8 + g.next(FORMS));
                        areas.push(format!("I{}:{c}{r}", r.saturating_sub(3) + 1));
                    }
                    if k > 0 {
                        areas.push(format!("I{0}:{1}{0}", r + 1, col(8 + k - 1)));
                    }
                    let depth = 1 + g.next(4);
                    let text = format!("={}", nested(&mut g, depth, &refs, &areas));
                    inputs.push((at(r, 8 + k), text));
                    forms.push(at(r, 8 + k));
                }
            }
            for wb in wbs.iter_mut() {
                for (a, v) in &values {
                    if !matches!(v, Value::Blank) {
                        wb.set_value(*a, v.clone());
                    }
                }
                for (a, t) in &inputs {
                    let _ = wb.set_input(*a, t);
                }
            }
            let compare = |wbs: &[Workbook; 2], what: &str| {
                assert_eq!(
                    wbs[0].debug_chain(),
                    wbs[1].debug_chain(),
                    "chain differs after {what}"
                );
                for a in &forms {
                    let (x, y) = (wbs[0].book().value(*a), wbs[1].book().value(*a));
                    let text = &inputs.iter().find(|(b, _)| b == a).unwrap().1;
                    assert!(
                        strict(&x, &y),
                        "{what} {a:?} {text}: lane {x:?}, interpreter {y:?}"
                    );
                }
            };
            let outs: Vec<String> = wbs.iter_mut().map(|w| report(&w.full_recalc())).collect();
            assert_eq!(outs[0], outs[1], "seed {seed}: full recalculation report");
            compare(&wbs, &format!("seed {seed} full"));

            let book = wbs[0].book();
            for a in &forms {
                let Some(fid) = book.model.formula_at(*a) else {
                    continue;
                };
                tried += 1;
                let has_area = inputs.iter().any(|(b, t)| b == a && t.contains(':'));
                area_tried += has_area as u64;
                let f = book.model.formula(fid);
                let Some((lane, b)) = scalar_program(book, fid, None) else {
                    continue;
                };
                hits += 1;
                area_hits += has_area as u64;
                branchy += b as u64;
                let text = &inputs.iter().find(|(b, _)| b == a).unwrap().1;
                new_hits += ARGS_FNS.iter().any(|n| text.contains(n)) as u64;
                gaps += (text.contains(",,") || text.contains("(,") || text.contains(",)")) as u64;
                other += text.contains("Sheet2!") as u64;
                let mut ctx = EvalCtx::for_formula(book, f.addr, fid);
                let interp = eval_formula(&mut ctx, &f.formula.root);
                let text = &inputs.iter().find(|(b, _)| b == a).unwrap().1;
                assert!(ctx.interrupt.is_none(), "{text}: interpreter interrupted");
                assert!(
                    strict(&lane, &interp),
                    "{a:?} {text}: lane {lane:?}, interpreter {interp:?}"
                );
                let mut cache = FormatCache::default();
                if let Some((par, _)) = scalar_program(book, fid, Some(&mut cache)) {
                    assert!(
                        strict(&par, &interp),
                        "{a:?} {text} (worker): lane {par:?}, interpreter {interp:?}"
                    );
                }
            }

            for wb in wbs.iter_mut() {
                wb.set_mode(CalcMode::Automatic);
            }
            for step in 0..20 {
                let sheet = if g.next(4) == 0 { s2 } else { s };
                let (a, v) = (
                    CellAddr::new(sheet, g.next(ROWS), g.next(4)),
                    pool[g.next(pool.len() as u32) as usize].clone(),
                );
                let outs: Vec<String> = wbs
                    .iter_mut()
                    .map(|w| format!("{:?}", w.set_value(a, v.clone())))
                    .collect();
                assert_eq!(outs[0], outs[1], "seed {seed} edit {step}: report");
                compare(&wbs, &format!("seed {seed} edit {step}"));
            }
        }
        eprintln!(
            "scalar programs: {tried} formulas, {hits} taken, {branchy} branchy; taken with an Imp::Args call {new_hits}, an omitted argument {gaps}, another sheet {other}; with an area {area_hits} of {area_tried}"
        );
        assert!(
            area_hits * 5 > area_tried,
            "areas: {area_hits} of {area_tried}"
        );
        assert!(new_hits * 5 > hits && gaps * 10 > hits && other * 5 > hits);
        assert!(
            hits * 10 > tried * 6,
            "the lane took only {hits} of {tried}"
        );
    }

    #[test]
    fn number_lane_errors_match_the_interpreter() {
        use xlcalc_calc::calc_fast::try_eval;
        use xlcalc_calc::eval::{eval_formula, EvalCtx};
        use xlcalc_core::XlError;
        let errs = [
            XlError::NULL,
            XlError::DIV0,
            XlError::VALUE,
            XlError::REF,
            XlError::NAME,
            XlError::NUM,
            XlError::NA,
            XlError::CALC,
            XlError::SPILL,
            XlError::GETTING_DATA,
        ];
        let mut pool: Vec<Value> = [0.0, 1.0, -1.0, 2.5, -4.0, 0.1, 1e300, 1e-300]
            .into_iter()
            .map(Value::Number)
            .collect();
        pool.extend(errs.map(Value::Error));
        pool.extend(errs.map(Value::Error));
        pool.extend([Value::Blank, Value::from("t"), Value::Bool(true)]);

        let sources = ["=LAMBDA(x,x)", "=SEQUENCE(3)", "=NA()", "=SQRT(-1)", "=1/0"];
        let lits = [
            "#NULL!", "#DIV/0!", "#VALUE!", "#REF!", "#NAME?", "#NUM!", "#N/A", "0", "2", "-3",
        ];
        let shapes = [
            "={x}+{y}",
            "={x}-{y}",
            "={x}*{y}",
            "={x}/{y}",
            "={x}^{y}",
            "=({x}+{y})*{z}",
            "={x}*({y}-{z})",
            "=-{x}",
            "={x}%",
            "=+{x}*{y}%",
            "={x}",
            "=-({x}-{y})",
            "=ROUND({x},{y})",
            "=ROUND({x}*2,1)+{y}",
            "=MOD({x},{y})",
            "=ABS({x})-{y}",
            "=SQRT({x})",
            "=LN({x})+1",
            "=IF(Sheet2!D1>0,{x},{y})",
            "=IF(Sheet2!D1<0,{x},{y})*2",
            "=CHOOSE(2,{x},{y},{z})",
            "=CHOOSE(1,{x},{y})+{z}",
            "=CHOOSE({x},1,2)",
            "=LET(a,{x},a+{y})",
            "={x}={y}",
            "={x}<{y}",
            "=AND({x}>0,{y}>0)",
            "=IF({x}>0,1,2)",
            "=SUM({x},{y})",
            "=MAX({x},{y})",
            "=N({x})",
            "=TEXT({x},\"0.0\")",
            "=INDEX(A1:C12,2,2)+{x}",
            "=SUMPRODUCT(A1:A3,C1:C3)+{x}",
            "=IFS(Sheet2!D1>0,{x},TRUE,{y})",
            "=SWITCH({x},1,{y},{z})",
            "=SWITCH(1,1,{y},{z})",
        ];
        const ROWS: u32 = 40;
        let (mut tried, mut hits, mut err_hits) = (0u64, 0u64, 0u64);
        for seed in 0..6u64 {
            let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x82);
            let threads = seed % 2 == 0;
            let mk = |fast: bool| {
                let mut wb = Workbook::new();
                wb.add_sheet("Sheet2").unwrap();
                wb.settings_edit(|e| e.options().no_fast_scalar = !fast);
                wb.settings_edit(|e| e.set_multi_threaded(threads));
                wb.set_mode(CalcMode::Manual);
                wb
            };
            let mut wbs = [mk(true), mk(false)];
            let s = wbs[0].book().model.sheet_at(0).id;
            let s2 = wbs[0].book().model.sheet_at(1).id;

            let mut values: Vec<(CellAddr, Value)> = Vec::new();
            let mut inputs: Vec<(CellAddr, String)> = Vec::new();
            for r in 0..ROWS {
                for (sh, c) in [(s, 0), (s, 2), (s2, 0)] {
                    let v = pool[g.next(pool.len() as u32) as usize].clone();
                    values.push((CellAddr::new(sh, r, c), v));
                }
                let b = if g.next(4) == 0 {
                    sources[g.next(sources.len() as u32) as usize].to_string()
                } else {
                    format!("=A{}", r + 1)
                };
                inputs.push((CellAddr::new(s, r, 1), b));
            }
            values.push((
                CellAddr::new(s2, 0, 3),
                Value::Number(1.0 - seed as f64 % 3.0),
            ));
            let mut forms: Vec<(CellAddr, String)> = Vec::new();
            let opnd = |g: &mut Rng| -> String {
                let r = 1 + g.next(ROWS);
                match g.next(6) {
                    0 => format!("A{r}"),
                    1 | 2 => format!("B{r}"),
                    3 => format!("Sheet2!A{r}"),
                    4 => format!("C{r}"),
                    _ => lits[g.next(lits.len() as u32) as usize].to_string(),
                }
            };
            for r in 0..ROWS {
                for c in 3..8 {
                    let f = shapes[g.next(shapes.len() as u32) as usize]
                        .replace("{x}", &opnd(&mut g))
                        .replace("{y}", &opnd(&mut g))
                        .replace("{z}", &opnd(&mut g));
                    forms.push((CellAddr::new(s, r, c), f));
                }
            }

            for r in 0..ROWS {
                let f = if r == 0 {
                    "=B1+1".to_string()
                } else {
                    format!("=I{}{}", r, ["+1", "*2", "-B1", "/C1"][g.next(4) as usize])
                };
                forms.push((CellAddr::new(s, r, 8), f));
            }
            for wb in wbs.iter_mut() {
                for (a, v) in &values {
                    if !matches!(v, Value::Blank) {
                        wb.set_value(*a, v.clone());
                    }
                }
                for (a, t) in inputs.iter().chain(&forms) {
                    let _ = wb.set_input(*a, t);
                }
            }
            let compare = |wbs: &[Workbook; 2], what: &str| {
                assert_eq!(
                    wbs[0].debug_chain(),
                    wbs[1].debug_chain(),
                    "chain differs after {what}"
                );
                for (a, t) in inputs.iter().chain(&forms) {
                    let (x, y) = (wbs[0].book().value(*a), wbs[1].book().value(*a));
                    let same = match (&x, &y) {
                        (Value::Number(p), Value::Number(q)) => p.to_bits() == q.to_bits(),
                        _ => format!("{x:?}") == format!("{y:?}"),
                    };
                    assert!(same, "{what} {a:?} {t}: lane {x:?}, interpreter {y:?}");
                }
            };
            let outs: Vec<String> = wbs.iter_mut().map(|w| report(&w.full_recalc())).collect();
            assert_eq!(outs[0], outs[1], "seed {seed}: full recalculation report");
            compare(&wbs, &format!("seed {seed} full"));
            let book = wbs[0].book();
            for (a, t) in &forms {
                let Some(fid) = book.model.formula_at(*a) else {
                    continue;
                };
                tried += 1;
                let f = book.model.formula(fid);
                let Some(lane) = try_eval(book, fid) else {
                    continue;
                };
                hits += 1;
                err_hits += matches!(lane, Value::Error(_)) as u64;
                let mut ctx = EvalCtx::for_formula(book, f.addr, fid);
                let interp = eval_formula(&mut ctx, &f.formula.root);
                assert!(ctx.interrupt.is_none(), "{t}: interpreter interrupted");
                assert!(
                    lane.same_as(&interp),
                    "{a:?} {t}: lane {lane:?}, interpreter {interp:?}"
                );
            }

            for wb in wbs.iter_mut() {
                wb.set_mode(CalcMode::Automatic);
            }
            for step in 0..30 {
                let sh = if g.next(3) == 0 { s2 } else { s };
                let a = CellAddr::new(sh, g.next(ROWS), [0, 2][g.next(2) as usize]);
                let v = pool[g.next(pool.len() as u32) as usize].clone();
                let outs: Vec<String> = wbs
                    .iter_mut()
                    .map(|w| report(&w.set_value(a, v.clone())))
                    .collect();
                assert_eq!(outs[0], outs[1], "seed {seed} edit {step}: report");
                compare(&wbs, &format!("seed {seed} edit {step} {a:?} {v:?}"));
            }

            let outs: Vec<String> = wbs
                .iter_mut()
                .map(|w| {
                    format!(
                        "{:?}",
                        w.delete_cells(s, xlcalc_core::address::Rect::new(0, 0, 4, 2), true)
                            .is_ok()
                    )
                })
                .collect();
            assert_eq!(outs[0], outs[1], "seed {seed} delete_cells");
            compare(&wbs, &format!("seed {seed} delete_cells"));
        }
        eprintln!("number lane errors: {tried} formulas, {hits} taken, {err_hits} errors");
        assert!(
            err_hits * 5 > tried,
            "only {err_hits} error results of {tried}"
        );
    }
}
