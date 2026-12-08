#[cfg(test)]
mod tests {
    use xlcalc_calc::functions::math::*;
    use xlcalc_core::{Value, XlError};
    use xlcalc_fnlib::mathk::round_decimal;

    #[test]
    fn div_ppa_flags() {
        assert_eq!(div_ppa(1.0, 5e-324), Err(XlError::DIV0));
        assert_eq!(div_ppa(1e308, 1e-10), Err(XlError::NUM));
        assert_eq!(div_ppa(6.0, 3.0), Ok(2.0));
    }

    #[test]
    fn decimal_rounding() {
        assert_eq!(
            round_decimal(
                1000000000000005.0,
                0,
                xlcalc_fnlib::mathk::RoundMode::HalfAway
            ),
            1000000000000000.0
        );
        assert_eq!(
            round_decimal(
                5.0 * 222222222222223.0,
                0,
                xlcalc_fnlib::mathk::RoundMode::HalfAway
            ),
            1111111111111110.0
        );
        assert_eq!(
            round_decimal(2.675, 2, xlcalc_fnlib::mathk::RoundMode::HalfAway),
            2.68
        );
        assert_eq!(
            round_decimal(-2.675, 2, xlcalc_fnlib::mathk::RoundMode::HalfAway),
            -2.68
        );
        assert_eq!(
            round_decimal(1234.5, -2, xlcalc_fnlib::mathk::RoundMode::HalfAway),
            1200.0
        );
        assert_eq!(
            round_decimal(1250.0, -2, xlcalc_fnlib::mathk::RoundMode::HalfAway),
            1300.0
        );
        assert_eq!(
            round_decimal(0.5, 0, xlcalc_fnlib::mathk::RoundMode::HalfAway),
            1.0
        );
        assert_eq!(
            round_decimal(9.99, 1, xlcalc_fnlib::mathk::RoundMode::HalfAway),
            10.0
        );
        assert_eq!(
            round_decimal(1.23456, 3, xlcalc_fnlib::mathk::RoundMode::Down),
            1.234
        );

        assert_eq!(
            round_decimal(1.23456, 3, xlcalc_fnlib::mathk::RoundMode::Up),
            1.2349999999999999
        );
        assert_eq!(
            round_decimal(0.0001, 2, xlcalc_fnlib::mathk::RoundMode::Up),
            0.01
        );
        assert_eq!(
            round_decimal(5.0, -2, xlcalc_fnlib::mathk::RoundMode::HalfAway),
            0.0
        );
        assert_eq!(
            round_decimal(50.0, -2, xlcalc_fnlib::mathk::RoundMode::HalfAway),
            100.0
        );
    }

    #[test]
    fn sumproduct_lockstep_equals_materialized() {
        use xlcalc::Workbook;
        use xlcalc_core::address::CellAddr;
        struct Lcg(u64);
        impl Lcg {
            fn next(&mut self, n: u64) -> u64 {
                self.0 = self
                    .0
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                (self.0 >> 33) % n
            }
        }
        fn col(c: u64) -> char {
            (b'A' + c as u8) as char
        }
        fn build(seed: u64, plain: bool) -> (Vec<String>, u64) {
            let mut g = Lcg(seed);
            let mut wb = Workbook::new();
            wb.settings_edit(|e| e.options().no_sumproduct_lockstep = plain);
            let s0 = wb.book().model.sheet_at(0).id;
            let s1 = wb.add_sheet("Other").unwrap();
            for sheet in [s0, s1] {
                for r in 0..10u32 {
                    for c in 0..6u32 {
                        let addr = CellAddr::new(sheet, r, c);
                        let (a, b) = (col(c as u64), r + 1);
                        match g.next(16) {
                            0..=5 => {
                                let n = g.next(2000) as f64 / 8.0 - 100.0;
                                wb.set_value(addr, Value::Number(n));
                            }
                            6 => {
                                wb.set_value(addr, Value::Number(1e300 * g.next(5) as f64));
                            }
                            7 => {
                                wb.set_value(addr, Value::text("abc"));
                            }
                            8 => {
                                wb.set_value(addr, Value::Bool(g.next(2) == 0));
                            }
                            9 => {
                                wb.set_value(addr, Value::text(""));
                            }
                            10 if g.next(4) == 0 => {
                                wb.set_value(addr, Value::Error(XlError::NA));
                            }
                            11 if g.next(3) == 0 => {
                                wb.set_formula(addr, "=1/0").unwrap();
                            }
                            12 => {
                                wb.set_formula(addr, &format!("=ROW()*{a}{}", b % 10 + 1))
                                    .ok();
                            }
                            13 => {
                                wb.set_formula(addr, "=\"\"").unwrap();
                            }
                            14 if g.next(6) == 0 => {
                                wb.set_formula(
                                    addr,
                                    &format!("=SUMPRODUCT({a}1:{a}10,{a}1:{a}10)"),
                                )
                                .unwrap();
                            }
                            15 if g.next(12) == 0 => {
                                wb.set_formula(addr, "=SEQUENCE(3)").unwrap();
                            }
                            _ => {}
                        }
                    }
                }
            }
            let mut out_cells = Vec::new();
            for i in 0..30u32 {
                let n = 1 + g.next(3);
                let (rows, cols) = (1 + g.next(8), 1 + g.next(3));
                let mut args = Vec::new();
                for _ in 0..n {
                    let (r0, c0) = (1 + g.next(5), g.next(4));
                    let (mut h, mut w) = (rows, cols);
                    if g.next(8) == 0 {
                        h = 1 + g.next(8);
                        w = 1 + g.next(3);
                    }

                    let r0 = if g.next(10) == 0 { r0 + 12 } else { r0 };
                    let sheet = if g.next(5) == 0 { "Other!" } else { "" };
                    args.push(format!(
                        "{sheet}{}{}:{}{}",
                        col(c0),
                        r0,
                        col(c0 + w - 1),
                        r0 + h - 1
                    ));
                }
                let f = format!("=SUMPRODUCT({})", args.join(","));
                let addr = CellAddr::new(s0, i, 9);
                wb.set_formula(addr, &f).unwrap();
                out_cells.push((addr, f));
            }
            wb.full_recalc();
            let mut res = Vec::new();
            for (addr, f) in out_cells {
                res.push(format!("{f} -> {:?}", wb.book().value(addr)));
            }
            for sheet in [s0, s1] {
                for r in 0..10u32 {
                    for c in 0..6u32 {
                        res.push(format!(
                            "{r},{c} {:?}",
                            wb.book().value(CellAddr::new(sheet, r, c))
                        ));
                    }
                }
            }
            (res, wb.book().calc.stats.sumproduct_lockstep)
        }
        let mut lockstep = 0;
        for seed in 0..120 {
            let (fast, n) = build(seed, false);
            let (slow, none) = build(seed, true);
            assert_eq!(fast, slow, "seed {seed}");
            assert_eq!(none, 0, "the plain arm took the lockstep path");
            lockstep += n;
        }
        assert!(lockstep > 500, "lockstep taken only {lockstep} times");
    }

    #[test]
    fn area_numbers_equal_visitor() {
        use xlcalc::Workbook;
        use xlcalc_core::address::CellAddr;
        struct Lcg(u64);
        impl Lcg {
            fn next(&mut self, n: u64) -> u64 {
                self.0 = self
                    .0
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                (self.0 >> 33) % n
            }
        }
        fn col(c: u64) -> char {
            (b'A' + c as u8) as char
        }
        const ROWS: u32 = 700;
        const FNS: [&str; 14] = [
            "COUNT", "AVERAGE", "AVERAGEA", "STDEV.S", "VAR.P", "STDEVA", "VARPA", "MAX", "MINA",
            "MEDIAN", "DEVSQ", "SUMSQ", "PRODUCT", "STDEVP",
        ];
        fn build(seed: u64, plain: bool) -> (Vec<String>, u64) {
            let mut g = Lcg(seed);
            let mut wb = Workbook::new();
            wb.settings_edit(|e| e.options().no_area_numbers = plain);
            let s0 = wb.book().model.sheet_at(0).id;
            let s1 = wb.add_sheet("Other").unwrap();

            let err_rate = g.next(3);
            for sheet in [s0, s1] {
                for c in 0..6u32 {
                    let fill = 2 + g.next(9);
                    for r in 0..ROWS {
                        if g.next(10) >= fill {
                            continue;
                        }
                        let addr = CellAddr::new(sheet, r, c);
                        let a = col(c as u64);
                        match g.next(40) {
                            0..=24 => {
                                let n = g.next(20000) as f64 / 8.0 - 1000.0;
                                wb.set_value(addr, Value::Number(n));
                            }
                            25 => {
                                wb.set_value(addr, Value::Number(1e300 * g.next(5) as f64));
                            }
                            26 => {
                                wb.set_value(addr, Value::text("abc"));
                            }
                            27 => {
                                wb.set_value(addr, Value::Bool(g.next(2) == 0));
                            }
                            28 => {
                                wb.set_value(addr, Value::text(""));
                            }
                            29 if g.next(30) < err_rate => {
                                wb.set_value(addr, Value::Error(XlError::NA));
                            }
                            30 if g.next(30) < err_rate => {
                                wb.set_formula(addr, "=1/0").unwrap();
                            }
                            31..=34 => {
                                let src = (r + 1 + g.next(ROWS as u64) as u32) % ROWS + 1;
                                wb.set_formula(addr, &format!("=ROW()*0.5+{a}{src}")).ok();
                            }
                            35 => {
                                wb.set_formula(addr, "=\"x\"").unwrap();
                            }
                            36 if g.next(20) == 0 => {
                                let f = FNS[g.next(FNS.len() as u64) as usize];
                                wb.set_formula(addr, &format!("={f}({a}1:{a}{ROWS})"))
                                    .unwrap();
                            }
                            37 if g.next(30) == 0 => {
                                wb.set_formula(addr, "=SEQUENCE(3)").unwrap();
                            }
                            _ => {}
                        }
                    }
                }
            }
            let mut out_cells = Vec::new();
            for i in 0..40u32 {
                let f = FNS[g.next(FNS.len() as u64) as usize];
                let mut args = Vec::new();
                for _ in 0..1 + g.next(3) {
                    let c0 = g.next(6);
                    let w = if g.next(3) == 0 {
                        1 + g.next(6 - c0)
                    } else {
                        1
                    };
                    let r0 = 1 + g.next(ROWS as u64 / 2);
                    let h = 1 + g.next(ROWS as u64 + 100);
                    let sheet = if g.next(5) == 0 { "Other!" } else { "" };
                    let one = format!("{sheet}{}{}:{}{}", col(c0), r0, col(c0 + w - 1), r0 + h - 1);
                    args.push(if g.next(8) == 0 {
                        format!("({one},{sheet}{}1:{}9)", col(c0), col(c0))
                    } else {
                        one
                    });
                }
                if g.next(6) == 0 {
                    args.push("2".into());
                }
                let f = format!("={f}({})", args.join(","));
                let addr = CellAddr::new(s0, i, 9);
                wb.set_formula(addr, &f).unwrap();
                out_cells.push((addr, f));
            }

            let mut res = vec![format!("evaluations {}", wb.full_recalc().evaluations)];
            for (addr, f) in out_cells {
                res.push(format!("{f} -> {:?}", wb.book().value(addr)));
            }
            for sheet in [s0, s1] {
                for r in 0..ROWS {
                    for c in 0..6u32 {
                        res.push(format!(
                            "{r},{c} {:?}",
                            wb.book().value(CellAddr::new(sheet, r, c))
                        ));
                    }
                }
            }
            (res, wb.book().calc.stats.area_numbers)
        }
        let mut taken = 0;
        for seed in 0..30 {
            let (fast, n) = build(seed, false);
            let (slow, none) = build(seed, true);
            assert_eq!(fast, slow, "seed {seed}");
            assert_eq!(none, 0, "the plain arm took the chunked path");
            taken += n;
        }
        assert!(taken > 500, "chunked path taken only {taken} times");
    }

    #[test]
    fn irr_mirr_flows_equal_cell_reader() {
        use xlcalc::Workbook;
        use xlcalc_core::address::CellAddr;
        struct Lcg(u64);
        impl Lcg {
            fn next(&mut self, n: u64) -> u64 {
                self.0 = self
                    .0
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                (self.0 >> 33) % n
            }
        }
        fn col(c: u64) -> char {
            (b'A' + c as u8) as char
        }
        const ROWS: u32 = 60;
        fn build(seed: u64, plain: bool) -> (Vec<String>, u64) {
            let mut g = Lcg(seed);
            let mut wb = Workbook::new();
            wb.settings_edit(|e| e.options().no_area_numbers = plain);
            let s0 = wb.book().model.sheet_at(0).id;
            let s1 = wb.add_sheet("Other").unwrap();
            let err_rate = g.next(4);
            for sheet in [s0, s1] {
                for c in 0..8u32 {
                    for r in 0..ROWS {
                        let addr = CellAddr::new(sheet, r, c);
                        let a = col(c as u64);
                        match g.next(60) {
                            0..=29 if c == 0 => {
                                wb.set_value(addr, Value::Number(-1000.0 - g.next(500) as f64));
                            }
                            0..=29 => {
                                let n = g.next(6000) as f64 / 8.0 - 150.0;
                                wb.set_value(addr, Value::Number(n));
                            }
                            30 => {
                                wb.set_value(addr, Value::Number(0.0));
                            }
                            31 => {
                                wb.set_value(addr, Value::Number(-0.0));
                            }
                            32 => {
                                wb.set_value(addr, Value::text("abc"));
                            }
                            33 => {
                                wb.set_value(addr, Value::text("12"));
                            }
                            34 => {
                                wb.set_value(addr, Value::Bool(g.next(2) == 0));
                            }
                            35 => {
                                wb.set_value(addr, Value::text(""));
                            }
                            36 if g.next(8) < err_rate => {
                                wb.set_value(addr, Value::Error(XlError::NA));
                            }
                            37 if g.next(8) < err_rate => {
                                wb.set_formula(addr, "=1/0").unwrap();
                            }
                            38..=42 => {
                                let src = (r + 1 + g.next(ROWS as u64) as u32) % ROWS + 1;
                                wb.set_formula(addr, &format!("=ROW()*3-{a}{src}")).ok();
                            }
                            43 => {
                                wb.set_formula(addr, "=\"x\"").unwrap();
                            }
                            44 => {
                                wb.set_formula(addr, "=TRUE").unwrap();
                            }
                            45 if g.next(10) == 0 => {
                                wb.set_formula(addr, &format!("=IRR(A{}:H{})", r + 1, r + 1))
                                    .unwrap();
                            }
                            46 if g.next(15) == 0 && c < 6 => {
                                wb.set_formula(addr, "=SEQUENCE(1,3,-50,40)").unwrap();
                            }
                            _ => {}
                        }
                    }
                }
            }
            let mut out_cells = Vec::new();
            for i in 0..60u32 {
                let c0 = g.next(8);
                let r0 = 1 + g.next(ROWS as u64 - 1);
                let (w, h) = match g.next(4) {
                    0 => (1, 2 + g.next(30)),
                    1 => (1 + g.next(8 - c0), 1 + g.next(4)),
                    _ => (8 - c0, 1),
                };
                let sheet = if g.next(5) == 0 { "Other!" } else { "" };
                let r1 = (r0 + h - 1).min(ROWS as u64 + 3);
                let range = format!("{sheet}{}{}:{}{}", col(c0), r0, col(c0 + w - 1), r1);
                let f = match g.next(4) {
                    0 => format!("=IRR({range})"),
                    1 => format!("=IRR({range},-0.2)"),
                    2 => format!("=MIRR({range},0.1,0.12)"),
                    _ => format!("=MIRR({range},-0.05,0.3)"),
                };
                let addr = CellAddr::new(s0, i, 10);
                wb.set_formula(addr, &f).unwrap();
                out_cells.push((addr, f));
            }
            let mut res = vec![format!("evaluations {}", wb.full_recalc().evaluations)];
            for (addr, f) in out_cells {
                res.push(format!("{f} -> {:?}", wb.book().value(addr)));
            }
            for sheet in [s0, s1] {
                for r in 0..ROWS {
                    for c in 0..8u32 {
                        res.push(format!(
                            "{r},{c} {:?}",
                            wb.book().value(CellAddr::new(sheet, r, c))
                        ));
                    }
                }
            }
            (res, wb.book().calc.stats.area_numbers)
        }
        let (mut taken, mut numbers, mut errors) = (0, 0, 0);
        for seed in 0..40 {
            let (fast, n) = build(seed, false);
            let (slow, none) = build(seed, true);
            assert_eq!(fast, slow, "seed {seed}");
            assert_eq!(none, 0, "the plain arm took the chunked path");
            taken += n;
            let results = fast
                .iter()
                .filter(|l| l.starts_with("=IRR") || l.starts_with("=MIRR"));
            for l in results {
                numbers += l.contains("Number") as u32;
                errors += l.contains("Error") as u32;
            }
        }
        assert!(taken > 1000, "chunked path taken only {taken} times");

        assert!(
            numbers > 300 && errors > 300,
            "{numbers} rates, {errors} errors"
        );
    }

    #[test]
    fn small_area_array_equals_sweep() {
        use xlcalc::Workbook;
        use xlcalc_core::address::CellAddr;
        struct Lcg(u64);
        impl Lcg {
            fn next(&mut self, n: u64) -> u64 {
                self.0 = self
                    .0
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                (self.0 >> 33) % n
            }
        }
        fn col(c: u64) -> char {
            (b'A' + c as u8) as char
        }
        const ROWS: u32 = 40;
        fn build(seed: u64, plain: bool) -> Vec<String> {
            let mut g = Lcg(seed);
            let mut wb = Workbook::new();
            wb.settings_edit(|e| e.options().no_small_area_array = plain);
            let s0 = wb.book().model.sheet_at(0).id;
            let s1 = wb.add_sheet("Other").unwrap();
            for sheet in [s0, s1] {
                for c in 0..8u32 {
                    for r in 0..ROWS {
                        let addr = CellAddr::new(sheet, r, c);
                        let a = col(c as u64);
                        match g.next(50) {
                            0..=24 if c < 4 => {
                                let n = g.next(6000) as f64 / 8.0 - 150.0;
                                wb.set_value(addr, Value::Number(n));
                            }
                            0..=24 => {
                                let d = 43831.0 + (c * 40 + g.next(30) as u32) as f64;
                                wb.set_value(addr, Value::Number(d));
                            }
                            25 => {
                                wb.set_value(addr, Value::text("abc"));
                            }
                            26 => {
                                wb.set_value(addr, Value::text(""));
                            }
                            27 => {
                                wb.set_value(addr, Value::Bool(g.next(2) == 0));
                            }
                            28 => {
                                wb.set_value(addr, Value::Error(XlError::NA));
                            }
                            29..=32 => {
                                let src = (r + 1 + g.next(ROWS as u64) as u32) % ROWS + 1;
                                wb.set_formula(addr, &format!("=ROW()*3-{a}{src}")).ok();
                            }
                            33 => {
                                wb.set_formula(addr, "=\"\"").unwrap();
                            }
                            34 => {
                                wb.set_formula(addr, "=1/0").unwrap();
                            }
                            35 if g.next(4) == 0 => {
                                wb.set_formula(addr, &format!("=SUM(A{}:H{}*1)", r + 1, r + 1))
                                    .unwrap();
                            }
                            36 if g.next(10) == 0 && c < 6 => {
                                wb.set_formula(addr, "=SEQUENCE(1,3,-50,40)").unwrap();
                            }
                            _ => {}
                        }
                    }
                }
            }
            let mut out_cells = Vec::new();
            for i in 0..80u32 {
                let rng = |g: &mut Lcg| {
                    let c0 = g.next(10);
                    let r0 = 1 + g.next(ROWS as u64 - 1);
                    let (w, h) = match g.next(4) {
                        0 => (1, 2 + g.next(12)),
                        1 => (1 + g.next(5), 1 + g.next(5)),
                        _ => (2 + g.next(8), 1),
                    };
                    let sheet = if g.next(5) == 0 { "Other!" } else { "" };
                    format!("{sheet}{}{}:{}{}", col(c0), r0, col(c0 + w - 1), r0 + h - 1)
                };
                let (a, b) = (rng(&mut g), rng(&mut g));
                let f = match g.next(6) {
                    0 => {
                        let (r, w) = (1 + g.next(ROWS as u64), 2 + g.next(3));
                        let (d1, d2) = (col(w - 1), col(4 + w - 1));
                        format!("=XNPV(0.08,A{r}:{d1}{r},E{r}:{d2}{r})")
                    }
                    1 => format!("=XIRR({a},{b})"),
                    2 => format!("=SUM(IFERROR({a}*1,7))"),
                    3 => format!("=CONCAT(IF(ISTEXT({a}),\"t\",IF(ISBLANK({a}),\"b\",\"o\")))"),
                    4 => format!("=ROWS({a}+0)+COUNTA({b}&\"\")"),

                    _ => format!("=INDEX({a}&\"\",1,1)"),
                };
                let addr = CellAddr::new(s0, i, 12);
                wb.set_formula(addr, &f).unwrap();
                out_cells.push((addr, f));
            }
            let mut res = vec![format!("evaluations {}", wb.full_recalc().evaluations)];
            for (addr, f) in out_cells {
                let v = wb.book().value(addr);
                res.push(format!("{f} -> {v:?} {}", v.is_cell_empty()));
            }
            for sheet in [s0, s1] {
                for r in 0..ROWS {
                    for c in 0..8u32 {
                        res.push(format!(
                            "{r},{c} {:?}",
                            wb.book().value(CellAddr::new(sheet, r, c))
                        ));
                    }
                }
            }
            res
        }
        let (mut numbers, mut markers) = (0, 0);
        for seed in 0..30 {
            let fast = build(seed, false);
            let slow = build(seed, true);
            assert_eq!(fast, slow, "seed {seed}");
            numbers += fast
                .iter()
                .filter(|l| l.starts_with("=XNPV") && l.contains("Number"))
                .count();
            markers += fast
                .iter()
                .filter(|l| l.starts_with("=INDEX") && l.ends_with("true"))
                .count();
        }
        assert!(numbers > 10, "only {numbers} XNPV results");
        assert!(markers > 3, "only {markers} empty-string markers");
    }

    #[test]
    fn sumproduct_lockstep_tall_ranges() {
        use xlcalc::Workbook;
        use xlcalc_core::address::CellAddr;
        let run = |plain: bool, err_a: Option<u32>, err_b: Option<u32>| {
            let mut wb = Workbook::new();
            wb.settings_edit(|e| e.options().no_sumproduct_lockstep = plain);
            let s = wb.book().model.sheet_at(0).id;
            for r in 0..1300u32 {
                let v = |k: u32| match (r * 7 + k) % 11 {
                    0 => Value::text("x"),
                    1 => Value::Bool(true),
                    2 => Value::Blank,
                    n => Value::Number(n as f64 * 0.37 + r as f64 * 1e-3),
                };
                for (c, k) in [(0u32, 1u32), (1, 2), (2, 3)] {
                    match v(k) {
                        Value::Blank => {}
                        x => {
                            wb.set_value(CellAddr::new(s, r, c), x);
                        }
                    }
                }
            }
            if let Some(r) = err_a {
                wb.set_value(CellAddr::new(s, r, 0), Value::Error(XlError::NUM));
            }
            if let Some(r) = err_b {
                wb.set_value(CellAddr::new(s, r, 1), Value::Error(XlError::NA));
            }
            let mut out = Vec::new();
            for (i, f) in [
                "=SUMPRODUCT(A1:A1300,B1:B1300)",
                "=SUMPRODUCT(A1:A1000,B301:B1300,C101:C1100)",
                "=SUMPRODUCT(A1:B1300,B1:C1300)",
                "=SUMPRODUCT(A200:A2000,B200:B2000)",
                "=SUMPRODUCT(B2:B1300,A1:A1299)",
            ]
            .iter()
            .enumerate()
            {
                let addr = CellAddr::new(s, i as u32, 6);
                wb.set_formula(addr, f).unwrap();
                out.push(format!("{:?}", wb.book().value(addr)));
            }
            out
        };
        for (a, b) in [
            (None, None),
            (Some(1100), None),
            (None, Some(30)),
            (Some(1100), Some(30)),
            (Some(700), Some(900)),
        ] {
            assert_eq!(run(false, a, b), run(true, a, b), "{a:?} {b:?}");
        }
    }
}
