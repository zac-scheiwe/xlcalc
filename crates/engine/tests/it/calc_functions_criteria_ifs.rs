#[cfg(test)]
mod tests {
    use xlcalc::Workbook;
    use xlcalc_core::address::CellAddr;
    use xlcalc_core::Value;
    use xlcalc_model::workbook::CalcMode;

    use xlcalc_calc::workbook::CalcStats;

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

    fn crit_cell(g: &mut Rng, r: u32, wild: bool) -> String {
        let n = r + 1;
        match g.next(24) {
            0..=3 => format!("{}", g.next(8)),
            4 => format!("t{}", g.next(4)),
            5 => String::new(),
            6 | 7 => format!("=C{n}*2"),
            8 => format!("=B{n}"),
            9 => "=1/0".into(),
            10 => format!("=IF(C{n}>3,\"t1\",C{n})"),
            11 => format!("=Sheet2!A{n}"),
            12 if wild => format!("=INDIRECT(\"C{n}\")"),
            13 if wild && r.is_multiple_of(50) => "=SEQUENCE(3)".into(),
            14 if wild && g.next(6) == 0 => format!("=A{n}"),
            15 if wild && g.next(6) == 0 => "=F1".into(),
            16 => "=TRUE".into(),
            17 => format!("=\"t\"&C{n}"),
            _ => format!("={}.5", g.next(8)),
        }
    }

    fn value_cell(g: &mut Rng, r: u32) -> String {
        let n = r + 1;
        match g.next(8) {
            0 | 1 => format!("{}", g.next(20) as f64 / 4.0),
            2 => format!("=A{n}+1"),
            3 => format!("=C{n}"),
            4 => "text".into(),
            5 => "=1/0".into(),
            _ => format!("={}", g.next(100)),
        }
    }

    fn step(wbs: &mut [Workbook; 2], rows: u32, what: &str, op: impl Fn(&mut Workbook) -> String) {
        let outs: Vec<String> = wbs.iter_mut().map(&op).collect();
        assert_eq!(outs[0], outs[1], "report differs after {what}");
        assert_eq!(
            wbs[0].debug_chain(),
            wbs[1].debug_chain(),
            "chain differs after {what}"
        );
        for si in 0..2 {
            let s = wbs[0].book().model.sheet_at(si).id;
            for r in 0..rows + 4 {
                for c in 0..7 {
                    let at = CellAddr::new(s, r, c);
                    let (x, y) = (wbs[0].book().value(at), wbs[1].book().value(at));
                    let same = match (&x, &y) {
                        (Value::Number(p), Value::Number(q)) => p.to_bits() == q.to_bits(),
                        _ => format!("{x:?}") == format!("{y:?}"),
                    };
                    assert!(same, "{si}:{r},{c}: {x:?} vs {y:?} after {what}");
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

    fn scenario(seed: u64, walk: bool) -> CalcStats {
        scenario_arm(seed, walk, false)
    }

    fn scenario_arm(seed: u64, walk: bool, skip: bool) -> CalcStats {
        let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x1f5);
        let rows = 560 + g.next(80);
        let mk = |fused: bool| {
            let mut wb = Workbook::new();
            wb.add_sheet("Sheet2").unwrap();
            wb.settings_edit(|e| e.options().no_fused_formulas = !fused && !skip);
            wb.settings_edit(|e| e.options().no_walk_skip = !fused && skip);
            if walk || seed % 3 == 1 {
                wb.settings_edit(|e| e.set_multi_threaded(false));
            }
            wb.set_mode(CalcMode::Manual);
            wb
        };
        let mut wbs = [mk(true), mk(false)];
        let s1 = wbs[0].book().model.sheet_at(0).id;
        let s2 = wbs[0].book().model.sheet_at(1).id;
        let n = rows;
        let a = format!("$A$1:$A${n}");
        let b = format!("$B$1:$B${n}");
        let c = format!("$C$1:$C${n}");
        let aggs = [
            format!("=SUMIF({a},\">2\",{b})"),
            format!("=SUMIF({a},\"t1\",{b})"),
            format!("=COUNTIF({a},2)"),
            format!("=COUNTIF({a},\"<>\")"),
            format!("=SUMIFS({b},{a},\">=1\",{c},\"<5\")"),
            format!("=COUNTIFS({a},\">0\",{b},\"<9\")"),
            format!("=AVERAGEIF({a},\">1\")"),
            format!("=MAXIFS({b},{a},\">=0\")"),
            format!("=COUNTIF({a},\"t*\")"),
            format!("=SUMIF({a},\"<3\")"),
            format!("=AVERAGEIFS({b},{a},\">0\")"),
            format!("=SUMIF(Sheet2!$A$1:$A${n},\">1\",{b})"),
        ];

        let wild = seed.is_multiple_of(2);
        let own = wild && seed.is_multiple_of(5);
        for r in 0..rows {
            let ins = [
                (s1, 0, crit_cell(&mut g, r, wild)),
                (s1, 1, value_cell(&mut g, r)),
                (s1, 2, format!("{}", g.next(9))),
                (
                    s2,
                    0,
                    if g.next(3) == 0 {
                        format!("=Sheet1!C{}", r + 1)
                    } else {
                        format!("{}", g.next(5))
                    },
                ),
            ];
            for (s, col, text) in ins {
                if text.is_empty() {
                    continue;
                }
                for w in wbs.iter_mut() {
                    w.set_input(CellAddr::new(s, r, col), &text).unwrap();
                }
            }
        }
        for (i, f) in aggs.iter().enumerate() {
            for w in wbs.iter_mut() {
                w.set_input(CellAddr::new(s1, i as u32, 5), f).unwrap();
                let on_s2 = if i == 11 {
                    f.clone()
                } else {
                    f.replace("$A", "Sheet1!$A")
                };
                w.set_input(CellAddr::new(s2, i as u32, 3), &on_s2).unwrap();
            }
        }
        if own {
            for w in wbs.iter_mut() {
                w.set_input(CellAddr::new(s1, 3, 0), &aggs[0]).unwrap();
            }
        }
        let mode = if seed.is_multiple_of(4) {
            CalcMode::Manual
        } else {
            CalcMode::Automatic
        };
        step(&mut wbs, rows, "full", |w| {
            w.set_mode(CalcMode::Automatic);
            let r = report(&w.full_recalc());
            w.set_mode(mode);
            r
        });
        for k in 0..25 {
            let r = g.next(rows);
            let col = g.next(3);
            let sh = if g.next(4) == 0 { s2 } else { s1 };
            let at = CellAddr::new(sh, r, if sh == s2 { 0 } else { col });
            match g.next(8) {
                0 | 1 => {
                    let v = g.next(9) as f64 * 0.5;
                    step(&mut wbs, rows, &format!("{k} value {at:?} {v}"), |w| {
                        report(&w.set_value(at, Value::Number(v)))
                    });
                }
                2..=4 => {
                    let text = match col {
                        0 => crit_cell(&mut g, r, wild),
                        1 => value_cell(&mut g, r),
                        _ => format!("{}", g.next(9)),
                    };
                    step(&mut wbs, rows, &format!("{k} input {at:?} {text}"), |w| {
                        w.set_input(at, &text)
                            .map(|r| report(&r))
                            .unwrap_or_default()
                    });
                }
                5 => step(&mut wbs, rows, &format!("{k} clear {at:?}"), |w| {
                    report(&w.clear(at))
                }),
                6 => step(&mut wbs, rows, &format!("{k} recalc"), |w| {
                    report(&w.recalc())
                }),
                _ => step(&mut wbs, rows, &format!("{k} full"), |w| {
                    report(&w.full_recalc())
                }),
            }
        }
        step(&mut wbs, rows, "final", |w| report(&w.full_recalc()));
        wbs[0].book().calc.stats
    }

    #[test]
    fn formula_columns_read_in_place_match_the_window_path() {
        let hits: u64 = (0..16)
            .map(|seed| scenario(seed, false).crit_formula_cells)
            .sum();
        assert!(hits > 10_000, "in-place formula reads: only {hits}");
    }

    #[test]
    fn formula_columns_read_in_place_under_the_walk_match_the_window_path() {
        let hits: u64 = (0..16)
            .map(|seed| scenario(seed, true).crit_walk_formula_cells)
            .sum();
        assert!(hits > 5_000, "in-place walk formula reads: only {hits}");
    }

    #[test]
    fn walk_skipping_calculated_rows_matches_reading_them_all() {
        let hits: u64 = (0..16)
            .map(|seed| scenario_arm(seed, true, true).crit_skip_hits)
            .sum();
        assert!(hits > 100, "interrupts found by skipping: only {hits}");
    }
}
