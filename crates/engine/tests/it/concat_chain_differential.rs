#[cfg(test)]
mod tests {
    use xlcalc::Workbook;
    use xlcalc_core::address::{CellAddr, SheetId};
    use xlcalc_core::text::wide::from_units;
    use xlcalc_core::Value;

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

    const ROWS: u32 = 24;
    const DATA_COLS: u32 = 4;
    const FORMULAS: u32 = 400;

    fn datum(i: u32) -> Option<Result<Value, String>> {
        let hi = from_units(&[0xD83D]);
        let lo = from_units(&[0xDE00]);
        Some(Ok(match i % 34 {
            0 => return None,
            1 => Value::Number(-0.0),
            2 => Value::Number(0.1 + 0.2),
            3 => Value::Number(1e15),
            4 => Value::Number(999_999_999_999_999.0),
            5 => Value::Number(123_456_789_012_345_680.0),
            6 => Value::Number(1.234_567_890_123_45e-200),
            7 => Value::Number(-1e300),
            8 => Value::Number(1e-5),
            9 => Value::Number(-12_345.678_901_234_5),
            10 => Value::Number(2f64.powi(53)),
            11 => Value::Number(-7.0),
            12 => Value::Number(0.000_123_456_789_012_345_67),
            13 => Value::Bool(true),
            14 => Value::Bool(false),
            15 => Value::Error(xlcalc_core::XlError::NA),
            16 => Value::Error(xlcalc_core::XlError::DIV0),
            17 => Value::from("k1"),
            18 => Value::from(""),
            19 => Value::from(format!("a{hi}").as_str()),
            20 => Value::from(format!("{lo}b").as_str()),
            21 => Value::from(hi.as_str()),
            22 => Value::from(lo.as_str()),
            23 => Value::from("x".repeat(20_000).as_str()),
            24 => Value::from("y".repeat(16_383).as_str()),
            25 => Value::from(format!("{}{hi}", "z".repeat(32_766)).as_str()),
            26 => Value::from("héllo\u{1F600}"),
            27 => return Some(Err("=\"\"".into())),
            28 => return Some(Err("=1/0".into())),
            29 => return Some(Err("=TRUE".into())),
            30 => Value::Number(4.0),
            31 => Value::Number(1e21),
            32 => Value::Number(-1e-21),
            _ => Value::from("-"),
        }))
    }

    fn cell(g: &mut Rng) -> String {
        let c = (b'A' + g.next(DATA_COLS) as u8) as char;
        let r = g.next(ROWS) + 1;
        if g.next(5) == 0 {
            format!("Sheet2!{c}{r}")
        } else {
            format!("{c}{r}")
        }
    }

    fn operand(g: &mut Rng, depth: u32) -> String {
        match g.next(16) {
            0 => "\"-\"".into(),
            1 => "\"\"".into(),
            2 => "1.5".into(),
            3 => "TRUE".into(),
            4 => "#N/A".into(),
            5 => "-0.1".into(),
            6 => format!("LEN({})", cell(g)),
            7 if depth < 2 => format!("({})", chain(g, depth + 1)),
            8 => "1E+300".into(),
            _ => cell(g),
        }
    }

    fn chain(g: &mut Rng, depth: u32) -> String {
        let n = 2 + g.next(6);
        let mut s = operand(g, depth);
        for _ in 1..n {
            s.push('&');
            s.push_str(&operand(g, depth));
        }
        s
    }

    fn run(seed: u64, threads: bool) {
        let mk = |flat: bool, lane: bool| {
            let mut wb = Workbook::new();
            wb.add_sheet("Sheet2").unwrap();
            wb.settings_edit(|e| {
                e.options().no_concat_chain = !flat;
                e.options().no_fast_scalar = !lane;
                if !threads {
                    e.set_threads(1);
                }
            });
            wb
        };
        let mut wbs = [mk(true, true), mk(false, true), mk(true, false)];
        let sheets: [SheetId; 2] = [
            wbs[0].book().model.sheet_at(0).id,
            wbs[0].book().model.sheet_at(1).id,
        ];
        let mut i = seed as u32;
        for (k, &s) in sheets.iter().enumerate() {
            for r in 0..ROWS {
                for c in 0..DATA_COLS {
                    i = i.wrapping_mul(7).wrapping_add(3 + k as u32);
                    let at = CellAddr::new(s, r, c);
                    match datum(i) {
                        None => {}
                        Some(Ok(v)) => wbs.iter_mut().for_each(|w| {
                            w.set_value(at, v.clone());
                        }),
                        Some(Err(f)) => wbs.iter_mut().for_each(|w| {
                            w.set_formula(at, &f).unwrap();
                        }),
                    }
                }
            }
        }
        let mut g = Rng(seed ^ 0xc0ca7);
        let s = sheets[0];
        let mut texts = Vec::new();
        for k in 0..FORMULAS {
            let f = format!("={}", chain(&mut g, 0));
            let at = CellAddr::new(s, k / 8, 6 + k % 8);
            for w in wbs.iter_mut() {
                w.set_formula(at, &f).unwrap();
            }
            texts.push((at, f));
        }
        let before = wbs[0].book().calc.stats.fast_hits;
        for w in wbs.iter_mut() {
            w.full_recalc();
        }
        let hits = wbs[0].book().calc.stats.fast_hits - before;
        assert!(
            hits >= FORMULAS as u64 / 2,
            "seed {seed}: only {hits} formulas took the lane"
        );
        for (at, f) in &texts {
            let vs: Vec<Value> = wbs.iter().map(|w| w.book().value(*at)).collect();
            let show = |v: &Value| format!("{v:?} {}", v.is_cell_empty());
            assert_eq!(
                show(&vs[0]),
                show(&vs[1]),
                "seed {seed}: {f} flat vs pairwise"
            );
            assert_eq!(
                show(&vs[0]),
                show(&vs[2]),
                "seed {seed}: {f} flat vs interpreter"
            );
        }
    }

    #[test]
    fn concat_chains_match_pairwise_and_interpreter() {
        for seed in 0..6 {
            run(seed, seed % 2 == 0);
        }
    }
}
