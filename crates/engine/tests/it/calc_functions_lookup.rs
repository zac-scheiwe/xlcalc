#[cfg(test)]
mod in_place_tests {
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

    fn col(c: u32) -> String {
        let mut s = String::new();
        let mut c = c + 1;
        while c > 0 {
            s.insert(0, (b'A' + ((c - 1) % 26) as u8) as char);
            c = (c - 1) / 26;
        }
        s
    }

    fn key_cell(g: &mut Rng, r: u32) -> String {
        match (r, g.next(40)) {
            (0, _) => "1".into(),
            (_, 0) => "text".into(),
            (_, 1) => "=1/0".into(),
            (_, 2) => format!("{}", g.next(2000)),
            (_, 3) => format!("=B{}", r + 1),
            (_, 4 | 5) => format!("{}", r * 3),
            _ => format!("=A{}+{}", r, 1 + g.next(3)),
        }
    }

    fn same(x: &Value, y: &Value) -> bool {
        match (x, y) {
            (Value::Number(p), Value::Number(q)) => p.to_bits() == q.to_bits(),
            _ => format!("{x:?}") == format!("{y:?}"),
        }
    }

    fn rep(r: &xlcalc_model::workbook::RecalcReport) -> String {
        format!(
            "n={} changed={:?} circ={:?} sheets={:?}",
            r.evaluations, r.changed, r.circular, r.sheets
        )
    }

    fn check(wbs: &mut [Workbook; 2], rows: u32, what: &str, op: &dyn Fn(&mut Workbook) -> String) {
        let outs: Vec<String> = wbs.iter_mut().map(op).collect();
        assert_eq!(outs[0], outs[1], "report differs after {what}");
        assert_eq!(wbs[0].debug_chain(), wbs[1].debug_chain(), "chain: {what}");
        let s = wbs[0].book().model.sheet_at(0).id;
        for r in 0..rows + 5 {
            for c in 0..42 {
                let at = CellAddr::new(s, r, c);
                let (x, y) = (wbs[0].book().value(at), wbs[1].book().value(at));
                assert!(same(&x, &y), "{r},{c}: {x:?} vs {y:?} after {what}");
            }
        }
    }

    fn scenario(seed: u64, walk: bool) -> u64 {
        let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x2d7);
        let rows = 200 + g.next(100);
        let mk = |fused: bool| {
            let mut wb = Workbook::new();
            wb.settings_edit(|e| e.options().no_fused_formulas = !fused);
            wb.settings_edit(|e| e.set_multi_threaded(!walk));
            wb.set_mode(CalcMode::Manual);
            wb
        };
        let mut wbs = [mk(true), mk(false)];
        let s = wbs[0].book().model.sheet_at(0).id;
        let n = rows;
        let hrow = rows + 2;
        let a = format!("$A$1:$A${n}");
        let ab = format!("$A$1:$B${n}");
        let hr = format!("$A${}:$AN${}", hrow + 1, hrow + 1);
        let hr2 = format!("$A${}:$AN${}", hrow + 2, hrow + 2);
        let hh = format!("$A${}:$AN${}", hrow + 1, hrow + 2);
        let fs = [
            format!("XLOOKUP(G1,{a},$B$1:$B${n},\"nf\",-1,2)"),
            format!("XLOOKUP(G1,{a},$B$1:$B${n},\"nf\",1,2)"),
            format!("XLOOKUP(G1,{a},$B$1:$B${n},\"nf\",1,-2)"),
            format!("XLOOKUP(G1,{a},$B$1:$B${n},\"nf\",0,2)"),
            format!("XLOOKUP(G1,{a},$B$1:$B${n},\"nf\",-1,1)"),
            format!("XLOOKUP(\"t*\",{a},$B$1:$B${n},\"nf\",2,-1)"),
            format!("XMATCH(G1,{a},-1,2)"),
            format!("XMATCH(G1,{a},1,-2)"),
            format!("XMATCH(G1,{a},0,-1)"),
            format!("XMATCH(G1,{hr},1,2)"),
            format!("XMATCH(G1,{hr},0,1)"),
            format!("MATCH(G1,{a},1)"),
            format!("MATCH(G1,{a},-1)"),
            format!("MATCH(G1,{hr},1)"),
            format!("VLOOKUP(G1,{ab},2,TRUE)"),
            format!("HLOOKUP(G1,{hh},2,TRUE)"),
            format!("LOOKUP(G1,{a},$B$1:$B${n})"),
            format!("LOOKUP(G1,{hr},{hr2})"),
            format!("LOOKUP({{1,50,400}},{a})"),
        ];
        let put = |wbs: &mut [Workbook; 2], r: u32, c: u32, t: &str| {
            for w in wbs.iter_mut() {
                w.set_input(CellAddr::new(s, r, c), t).unwrap();
            }
        };
        for r in 0..rows {
            let t = key_cell(&mut g, r);
            put(&mut wbs, r, 0, &t);
            let t = match g.next(4) {
                0 => format!("=A{}*2", r + 1),
                1 => "text".to_string(),
                _ => format!("{}", g.next(50)),
            };
            put(&mut wbs, r, 1, &t);
        }
        for c in 0..40u32 {
            let t = if c == 0 || g.next(15) == 0 {
                format!("{}", g.next(10))
            } else {
                format!("={}{}+{}", col(c - 1), hrow + 1, 1 + g.next(5))
            };
            put(&mut wbs, hrow, c, &t);
            put(&mut wbs, hrow + 1, c, &format!("=B{}", c + 1));
        }
        put(&mut wbs, 0, 6, &format!("{}", g.next(rows * 2)));
        for (i, f) in fs.iter().enumerate() {
            put(&mut wbs, i as u32, 8, &format!("={f}"));
        }

        if seed.is_multiple_of(4) {
            put(&mut wbs, 5, 0, &format!("={}", fs[11]));
            put(&mut wbs, 9, 1, "=I12");
        }
        check(&mut wbs, rows, "full", &|w| {
            w.set_mode(CalcMode::Automatic);
            let r = rep(&w.full_recalc());
            w.set_mode(if seed.is_multiple_of(3) {
                CalcMode::Manual
            } else {
                CalcMode::Automatic
            });
            r
        });
        for k in 0..30 {
            let r = g.next(rows);
            let c = g.next(2);
            let at = CellAddr::new(s, r, c);
            match g.next(8) {
                0 | 1 => {
                    let v = g.next(rows * 2) as f64 + 0.5 * g.next(2) as f64;
                    check(&mut wbs, rows, &format!("{k} value {at:?} {v}"), &|w| {
                        rep(&w.set_value(at, Value::Number(v)))
                    });
                }
                2 | 3 => {
                    let t = if c == 0 {
                        key_cell(&mut g, r)
                    } else {
                        format!("={}{}", col(g.next(3)), g.next(rows) + 1)
                    };
                    check(&mut wbs, rows, &format!("{k} input {at:?} {t}"), &|w| {
                        w.set_input(at, &t).map(|r| rep(&r)).unwrap_or_default()
                    });
                }
                4 => {
                    let at = CellAddr::new(s, 0, 6);
                    let t = format!("{}", g.next(rows * 2));
                    check(&mut wbs, rows, &format!("{k} key {t}"), &|w| {
                        w.set_input(at, &t).map(|r| rep(&r)).unwrap_or_default()
                    });
                }
                5 => check(&mut wbs, rows, &format!("{k} clear {at:?}"), &|w| {
                    rep(&w.clear(at))
                }),
                6 => check(
                    &mut wbs,
                    rows,
                    &format!("{k} recalc"),
                    &|w| rep(&w.recalc()),
                ),
                _ => check(&mut wbs, rows, &format!("{k} full"), &|w| {
                    rep(&w.full_recalc())
                }),
            }
        }
        check(&mut wbs, rows, "final", &|w| rep(&w.full_recalc()));
        wbs[0].book().calc.stats.formula_hits
    }

    #[test]
    fn lookups_over_formula_lines_match_the_copying_path() {
        let n: u64 = (0..12)
            .map(|seed| scenario(seed, seed.is_multiple_of(2)))
            .sum();
        assert!(n > 5_000, "in-place formula reads: only {n}");
    }
}
