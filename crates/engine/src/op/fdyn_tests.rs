#[cfg(test)]
mod tests {
    use crate::Workbook;
    use xlcalc_core::address::CellAddr;

    #[test]
    fn ref_shortcut_agrees_with_the_full_read() {
        let mut w = Workbook::new();
        let s1 = w.book().model.sheet_at(0).id;
        let names = [
            "Data",
            "A1",
            "R1C1",
            "it's",
            "Sheet 2",
            "TRUE",
            "a!b",
            "x.y",
            "1",
            "Z9",
            "RC",
            "\u{fc}",
            "C",
            "R",
            "[x]",
            "a,b",
            "a b c",
            "Summary 2024",
            "-",
            "SUM",
        ];
        for n in names {
            let _ = w.add_sheet(n);
        }
        w.define_name("kcf", "=Sheet1!$H$1:$H$3", None).unwrap();
        w.define_name("zzname", "=1", None).unwrap();
        let mut seed = 0x9e3779b97f4a7c15u64;
        let mut next = move |n: usize| {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            ((seed >> 33) as usize) % n
        };
        let letters = ["A", "B", "Z", "AA", "XFD", "R", "C", "RC", "ZZ"];
        let mut checked = 0;
        for k in 0..6000 {
            let host = CellAddr::new(s1, next(40) as u32, next(40) as u32);
            let sheet = match next(4) {
                0 => String::new(),
                _ => {
                    let q = names[next(names.len())].replace('\'', "''");
                    format!("'{q}'!")
                }
            };
            let d1 = if next(3) == 0 { "$" } else { "" };
            let d2 = if next(3) == 0 { "$" } else { "" };
            let text = format!(
                "{sheet}{d1}{}{d2}{}",
                letters[next(letters.len())],
                1 + next(1000)
            );
            let Ok((f, _)) = w
                .book()
                .model
                .compile_normalized(&text, host, w.book().compile_env())
            else {
                continue;
            };
            xlcalc_formula::formula::walk(&f.root, &mut |n| {
                if !xlcalc_formula::formula::classes::plain_cell_ref(n) {
                    return;
                }
                checked += 1;
                let env = xlcalc_model::legacy::LegacyEnv::info(w.book().model, host);
                let full = {
                    let e = xlcalc_calc::eval::fdyn::expr_of(w.book(), host, n);
                    let multi = e
                        .as_ref()
                        .and_then(|e| xlcalc_model::legacy::name_root_can_multi(&env, e));
                    let info = e
                        .map(|e| xlcalc_model::legacy::leaf_info(&env, &e))
                        .unwrap_or(0);
                    (multi, info)
                };
                assert_eq!(full, (None, 0), "{text} (case {k})");
            });
        }
        assert!(
            checked > 2000,
            "only {checked} references reached the check"
        );
    }

    fn random_formula(next: &mut dyn FnMut(usize) -> usize, depth: u32) -> String {
        let leaves = [
            "A1",
            "$B$2",
            "C3",
            "Sheet1!D4",
            "'Sheet 2'!E5",
            "1",
            "0",
            "2.5",
            "-3",
            "\"x\"",
            "TRUE",
            "A1:B3",
            "kcf",
            "nosuch",
            "{1,2;3,4}",
            "#N/A",
            "ROW()",
            "A:A",
            "1:1",
            "Sheet1:Sheet2!A1",
        ];
        if depth == 0 || next(4) == 0 {
            return leaves[next(leaves.len())].to_string();
        }
        match next(9) {
            0 => format!("-{}", random_formula(next, depth - 1)),
            1 => format!("{}%", random_formula(next, depth - 1)),
            2 => format!("({})", random_formula(next, depth - 1)),
            3 => {
                let f = [
                    "SUM", "IF", "INDEX", "ROW", "OFFSET", "MATCH", "VLOOKUP", "CHOOSE", "ABS",
                ];
                let n = 1 + next(3);
                let args: Vec<String> = (0..n).map(|_| random_formula(next, depth - 1)).collect();
                format!("{}({})", f[next(f.len())], args.join(","))
            }
            4 => format!("@{}", random_formula(next, depth - 1)),
            _ => {
                let ops = [
                    "+", "-", "*", "/", "^", "&", "=", "<>", "<", ">=", ":", " ", "+", "-", "*",
                ];
                format!(
                    "{}{}{}",
                    random_formula(next, depth - 1),
                    ops[next(ops.len())],
                    random_formula(next, depth - 1)
                )
            }
        }
    }

    #[test]
    fn scalar_arithmetic_never_flips() {
        let mut w = Workbook::new();
        let s1 = w.book().model.sheet_at(0).id;
        w.add_sheet("Sheet 2").unwrap();
        w.add_sheet("Sheet3").unwrap();
        w.define_name("kcf", "=Sheet1!$H$1:$H$3", None).unwrap();
        let mut seed = 0x1234_5678_9abc_def1u64;
        let mut next = move |n: usize| {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            ((seed >> 33) as usize) % n
        };
        let (mut plain, mut flipping, mut total) = (0, 0, 0);
        for k in 0..20_000 {
            let depth = 1 + next(4) as u32;
            let text = random_formula(&mut next, depth);
            let host = CellAddr::new(s1, next(30) as u32, next(30) as u32);
            let Ok((f, _)) = w
                .book()
                .model
                .compile_normalized(&text, host, w.book().compile_env())
            else {
                continue;
            };
            total += 1;
            let full = xlcalc_calc::eval::fdyn::root_flips_full(w.book(), host, &f.root);
            if full {
                flipping += 1;
            }
            if xlcalc_formula::formula::classes::scalar_arithmetic(&f.root, 0) {
                plain += 1;
                assert!(!full, "{text} (case {k}) flips in the full replay");
                assert!(!xlcalc_calc::eval::fdyn::root_flips(
                    w.book(),
                    host,
                    &f.root
                ));
            }
        }
        assert!(
            plain > 1500 && flipping > 100,
            "{plain} plain, {flipping} flipping of {total}"
        );
    }

    #[test]
    fn class_table_follows_a_replaced_formula() {
        let mut w = Workbook::new();
        let s = w.book().model.sheet_at(0).id;
        let host = CellAddr::new(s, 4, 13);
        w.set_legacy_input(host, "=IFERROR($C$4:$E$9,\"none\")")
            .unwrap();
        let fid = w.book().model.formula_at(host).unwrap();
        for k in 0..100_000 {
            let (f, _) = w
                .book()
                .model
                .compile_normalized("IFERROR($C$4:$E$9,\"none\")", host, w.book().compile_env())
                .unwrap();
            w.book_mut().model.formula_mut(fid).formula = std::sync::Arc::new(f);

            if k % 3 != 0 {
                continue;
            }
            let got = xlcalc_calc::eval::fdyn::stored_classes(w.book(), fid, false);
            let root = &w.book().model.formula(fid).formula.root;
            let want = xlcalc_formula::formula::classes::body_classes(
                root,
                xlcalc_formula::formula::classes::MASK_OPERATOR,
                false,
            );
            assert!(*got == want, "stale class table at replacement {k}");
        }
    }

    #[test]
    fn formula_entry_never_flips() {
        let mut w = Workbook::new();
        let s = w.book().model.sheet_at(0).id;
        let (d, l) = (CellAddr::new(s, 5, 5), CellAddr::new(s, 6, 5));
        w.set_input(d, "=VLOOKUP(1,A1:B3,A1:A2)").unwrap();
        w.set_legacy_input(l, "=VLOOKUP(1,A1:B3,A1:A2)").unwrap();
        assert!(xlcalc_calc::eval::fdyn::cached(w.book(), d));
        assert!(!xlcalc_calc::eval::fdyn::cached(w.book(), l));
    }

    #[test]
    fn name_body_flips_at_definition() {
        let mut w = Workbook::new();
        let s1 = w.book().model.sheet_at(0).id;
        for (r, v) in [(0u32, "1"), (1, "2"), (2, "3")] {
            w.set_input(CellAddr::new(s1, r, 7), v).unwrap();
        }
        w.define_name("kcc", "=1/3", None).unwrap();
        w.define_name("kff", "=Sheet1!$H$1:$H$3*2", None).unwrap();
        w.define_name("kcf", "=kcc+kff", None).unwrap();
        let (f, l) = (CellAddr::new(s1, 1, 9), CellAddr::new(s1, 2, 9));
        w.set_input(f, "=SUM(kcf)").unwrap();
        w.set_legacy_input(l, "=SUM(kcf)").unwrap();
        for a in [f, l] {
            assert!(
                matches!(w.book().value(a), xlcalc_core::Value::Number(x) if (x - 13.0).abs() < 1e-9)
            );
        }
    }

    #[test]
    fn name_lift_follows_the_dynamic_mode() {
        let mut w = Workbook::new();
        let s = w.book().model.sheet_at(0).id;
        for (r, v) in [(1u32, "10"), (2, "20"), (3, "30"), (4, "40")] {
            w.set_input(CellAddr::new(s, r, 0), v).unwrap();
        }
        w.define_name("rowsb", "=OFFSET($A$1,ROW($A$2:$A$4)-1,0)", None)
            .unwrap();
        w.define_name("nB", "=OFFSET($A$1,{1;2;3},0)", None)
            .unwrap();
        w.define_name("nE", "=INDEX($A$1:$A$4,{2;3;4})", None)
            .unwrap();
        let mut run = |row: u32, f: &str, legacy: bool| {
            let a = CellAddr::new(s, row, 3);
            if legacy {
                w.set_legacy_input(a, f).unwrap();
            } else {
                w.set_formula(a, f).unwrap();
            }
            w.calculate();
            (
                xlcalc_calc::eval::fdyn::cached(w.book(), a),
                w.book().value(a),
            )
        };
        let f = "=MMULT(TRANSPOSE(SUBTOTAL(9,rowsb)),{1;1;1})";
        let (d, v) = run(20, f, false);
        assert!(d && matches!(v, xlcalc_core::Value::Number(x) if x == 60.0));
        assert!(matches!(run(21, f, true).1, xlcalc_core::Value::Error(_)));
        let f = "=SUMPRODUCT(SUBTOTAL(9,rowsb)*1)";
        let (d, v) = run(22, f, false);
        assert!(!d && matches!(v, xlcalc_core::Value::Number(x) if x == 10.0));
        let f = "=ROWS(LET(x,UNIQUE(nB),x))";
        let (d, v) = run(23, f, false);
        assert!(!d && matches!(v, xlcalc_core::Value::Number(x) if x == 1.0));
        let f = "=LET(f,LAMBDA(x,IF(x>1,x,0)),SUM(f(A2:A4)))";
        assert!(matches!(run(24, f, false).1, xlcalc_core::Value::Number(x) if x == 60.0));

        for (k, (f, flip)) in [
            ("=SUBTOTAL(9,nB)", true),
            ("=SUBTOTAL(9,rowsb)", true),
            ("=SUBTOTAL(9,OFFSET($A$1,{1;2;3},0))", true),
            ("=COUNTIF(nB,\">0\")", true),
            ("=SUM(nB)", false),
            ("=SUBTOTAL(9,A2:A4)", false),
        ]
        .into_iter()
        .enumerate()
        {
            assert_eq!(run(50 + k as u32, f, false).0, flip, "{f}");
        }

        let (d, v) = run(25, "=ROW(nE)", false);
        assert!(d && matches!(v, xlcalc_core::Value::Error(_)));
    }
}
