#[cfg(test)]
mod tests {
    use xlcalc::{parse_cell_ref, Workbook};
    use xlcalc_core::address::CellAddr;
    use xlcalc_core::{Value, XlError};

    struct Rng(u64);
    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            self.0
        }
        fn below(&mut self, n: u64) -> u64 {
            self.next() % n
        }
    }

    fn number(g: &mut Rng) -> f64 {
        match g.below(6) {
            0 => g.below(100) as f64,
            1 => g.below(1000) as f64 / 10.0,
            2 => (g.below(1000) as f64 - 500.0) * 0.1,
            3 => 1e15 + g.below(8) as f64,
            4 => -1e15 - g.below(8) as f64 / 4.0,
            _ => g.below(1 << 20) as f64 / 3.0 - 1e5,
        }
    }

    #[test]
    fn cached_sum_matches_plain_across_edits() {
        let mut g = Rng(0x9e37_79b9_7f4a_7c15);
        let mut wb = Workbook::empty();
        let s = wb.add_sheet("P").unwrap();
        let rows = 3000u32;
        let at = |wb: &Workbook, a1: &str| parse_cell_ref(wb, a1, s).unwrap();
        for round in 0..12 {
            for r in 0..if round == 5 { 2 * rows } else { rows } {
                let r = r % rows;
                if round > 0 && round != 5 && g.below(60) != 0 {
                    continue;
                }
                let v = match g.below(40) {
                    0 => Value::Blank,
                    1 => Value::from("txt"),
                    2 => Value::Bool(g.below(2) == 0),
                    3 if round % 4 == 3 => Value::Error(XlError::NA),
                    _ => Value::Number(number(&mut g)),
                };
                let a = at(&wb, &format!("A{}", r + 1));
                wb.set_value(a, v);
            }
            for _ in 0..30 {
                let n = 1 + g.below(rows as u64);
                let top = 1 + g.below(3);
                let row = 1 + g.below(rows as u64);
                let (c1, c2) = (at(&wb, &format!("C{row}")), at(&wb, &format!("D{row}")));
                wb.set_formula(c1, &format!("=SUM($A${top}:A{n})")).unwrap();
                wb.set_formula(c2, &format!("=SUM($A${top}:A{n},0)"))
                    .unwrap();
            }
            wb.full_recalc();
            for row in 1..=rows {
                let (c1, c2) = (at(&wb, &format!("C{row}")), at(&wb, &format!("D{row}")));
                match (wb.book().value(c1), wb.book().value(c2)) {
                    (Value::Number(x), Value::Number(y)) => {
                        assert_eq!(x.to_bits(), y.to_bits(), "row {row} round {round}")
                    }
                    (x, y) => assert_eq!(format!("{x:?}"), format!("{y:?}")),
                }
            }
        }
    }

    #[test]
    fn interleaved_entry_matches_plain() {
        let mut g = Rng(0x1234_5678_9abc_def1);
        let mut wb = Workbook::empty();
        let s = wb.add_sheet("P").unwrap();
        let at = |wb: &Workbook, a1: &str| parse_cell_ref(wb, a1, s).unwrap();
        for r in 1..=2500u32 {
            let a = at(&wb, &format!("A{r}"));
            wb.set_value(a, Value::Number(number(&mut g)));
            if g.below(50) == 0 {
                let e = at(&wb, &format!("A{}", 1 + g.below(r as u64)));
                wb.set_value(e, Value::Number(number(&mut g)));
            }
            let (c1, c2) = (at(&wb, &format!("C{r}")), at(&wb, &format!("D{r}")));
            wb.set_formula(c1, &format!("=SUM($A$1:A{r})")).unwrap();
            wb.set_formula(c2, &format!("=SUM($A$1:A{r},0)")).unwrap();
            if r % 97 == 0 {
                match (wb.book().value(c1), wb.book().value(c2)) {
                    (Value::Number(x), Value::Number(y)) => assert_eq!(x.to_bits(), y.to_bits()),
                    (x, y) => assert_eq!(format!("{x:?}"), format!("{y:?}")),
                }
            }
        }
        wb.full_recalc();
        for r in 1..=2500u32 {
            let (c1, c2) = (at(&wb, &format!("C{r}")), at(&wb, &format!("D{r}")));
            match (wb.book().value(c1), wb.book().value(c2)) {
                (Value::Number(x), Value::Number(y)) => {
                    assert_eq!(x.to_bits(), y.to_bits(), "row {r}")
                }
                (x, y) => assert_eq!(format!("{x:?}"), format!("{y:?}")),
            }
        }
    }

    #[test]
    fn column_cache_matches_plain() {
        const FNS: [&str; 6] = ["SUM", "COUNT", "COUNTA", "AVERAGE", "MIN", "MAX"];
        const REFS: [&str; 9] = [
            "P!A:A",
            "P!$A$1:$A$1500",
            "P!A3:A2000",
            "P!B:B",
            "P!C:C",
            "P!C10:C900",
            "P!D:D",
            "Dyn",
            "P!A1:A600",
        ];
        fn build(plain: bool, seed: u64) -> (Workbook, Vec<CellAddr>) {
            let mut g = Rng(seed);
            let mut wb = Workbook::empty();
            wb.settings_edit(|e| e.options().no_column_cache = plain);
            let p = wb.add_sheet("P").unwrap();
            let f = wb.add_sheet("F").unwrap();
            wb.define_name("Dyn", "=OFFSET(P!$A$1,0,0,COUNT(P!$A:$A),1)", None)
                .unwrap();
            for r in 0..2400u32 {
                for c in 0..4u32 {
                    if c == 3 && r % 3 != 0 {
                        continue;
                    }
                    let v = cell(&mut g, c, 1);
                    put(&mut wb, CellAddr::new(p, r, c), v);
                }
            }
            let mut outs = Vec::new();
            for (i, fname) in FNS.iter().enumerate() {
                for (j, rf) in REFS.iter().enumerate() {
                    let a = CellAddr::new(f, j as u32, i as u32);
                    wb.set_formula(a, &format!("={fname}({rf})")).unwrap();
                    outs.push(a);
                }
            }
            (wb, outs)
        }

        fn cell(g: &mut Rng, c: u32, err: u64) -> Result<Value, String> {
            Ok(match g.below(40) {
                0 => Value::Blank,
                1 => Value::from("txt"),
                2 => Value::Bool(g.below(2) == 0),
                3 => Value::from(""),
                4 if c == 1 => return Err(format!("=ROW()*0.5+{}", g.below(9))),
                5..=7 if c == 2 && g.below(4) < err => Value::Error(XlError::NA),
                8 if c == 0 && err > 1 => Value::Error(XlError::DIV0),
                _ => Value::Number(number(g)),
            })
        }
        fn put(wb: &mut Workbook, a: CellAddr, v: Result<Value, String>) {
            match v {
                Ok(Value::Blank) => {
                    wb.clear(a);
                }
                Ok(v) => {
                    wb.set_value(a, v);
                }
                Err(f) => {
                    wb.set_formula(a, &f).unwrap();
                }
            }
        }
        fn shown(wb: &Workbook, outs: &[CellAddr]) -> Vec<String> {
            outs.iter()
                .map(|&a| match wb.book().value(a) {
                    Value::Number(x) => format!("{:016x}", x.to_bits()),
                    v => format!("{v:?}"),
                })
                .collect()
        }
        for seed in [0x51u64, 0x9e37_79b9_7f4a_7c15, 0xdead_beef] {
            let (mut cached, outs) = build(false, seed);
            let (mut plain, _) = build(true, seed);
            let p = cached.book().model.sheet_at(0).id;
            assert_eq!(
                shown(&cached, &outs),
                shown(&plain, &outs),
                "seed {seed:x} start"
            );
            let mut g = Rng(seed ^ 0x5555);
            for round in 0..10 {
                let err = round % 3;
                for _ in 0..1 + g.below(30) {
                    let (r, c) = (g.below(2400) as u32, g.below(4) as u32);
                    let v = cell(&mut g, c, err);
                    for wb in [&mut cached, &mut plain] {
                        put(wb, CellAddr::new(p, r, c), v.clone());
                    }
                }
                match g.below(5) {
                    0 => {
                        let (at, n) = (g.below(2000) as u32, 1 + g.below(4) as u32);
                        for wb in [&mut cached, &mut plain] {
                            wb.insert_rows(p, at, n).unwrap();
                        }
                    }
                    1 => {
                        let (at, n) = (g.below(2000) as u32, 1 + g.below(4) as u32);
                        for wb in [&mut cached, &mut plain] {
                            wb.delete_rows(p, at, n).unwrap();
                        }
                    }
                    2 => {
                        for wb in [&mut cached, &mut plain] {
                            wb.full_recalc();
                        }
                    }
                    _ => {}
                }
                assert_eq!(
                    shown(&cached, &outs),
                    shown(&plain, &outs),
                    "seed {seed:x} round {round}"
                );
            }
            assert!(cached.book().calc.sum_cache.holds(&(p, 0, 0)));
            assert!(!plain.book().calc.sum_cache.holds(&(p, 0, 0)));
        }
    }

    #[test]
    fn cache_is_really_used() {
        let mut wb = Workbook::empty();
        let s = wb.add_sheet("P").unwrap();
        for r in 0..2000u32 {
            let a = parse_cell_ref(&wb, &format!("A{}", r + 1), s).unwrap();
            wb.set_value(a, Value::Number(r as f64 * 0.1));
        }
        let f = parse_cell_ref(&wb, "C1", s).unwrap();
        wb.set_formula(f, "=SUM($A$1:A1500)").unwrap();
        wb.full_recalc();
        assert!(wb.book().calc.sum_cache.holds(&(s, 0, 0)));
    }

    #[test]
    fn subtotal_matches_aggregate_collecting_path() {
        let mut g = Rng(0x5eed_0123_4567_89ab);
        let mut wb = Workbook::empty();
        let s = wb.add_sheet("P").unwrap();
        let at = |wb: &Workbook, a1: &str| parse_cell_ref(wb, a1, s).unwrap();
        let rows = 400u32;
        for round in 0..6 {
            let errs = round % 2 == 1;
            for r in 1..=rows {
                for (col, c) in ["A", "B"].iter().enumerate() {
                    let a = at(&wb, &format!("{c}{r}"));
                    let v = match g.below(30) {
                        0 => Value::Blank,
                        1 => Value::from("txt"),
                        2 => Value::Bool(g.below(2) == 0),
                        3 if errs => Value::Error(XlError::NA),
                        _ => Value::Number(number(&mut g)),
                    };
                    wb.set_value(a, v);
                    if col == 1 && g.below(25) == 0 {
                        let f = ["=SUBTOTAL(9,A1:A3)", "=1+AGGREGATE(9,0,A1:A3)", "=A1*2"]
                            [g.below(3) as usize];
                        wb.set_formula(a, f).unwrap();
                    }
                }
            }
            if round >= 2 {
                for _ in 0..40 {
                    let r = g.below(rows as u64) as u32;
                    wb.set_rows_hidden(s, r, 1 + g.below(3) as u32, g.below(3) != 0)
                        .unwrap();
                }
            }
            let mut n = 1;
            for f in 1..=11 {
                for refs in [
                    "A1:A400",
                    "B1:B400",
                    "A1:B400",
                    "A5:A60,B7:B90",
                    "A100:A100",
                ] {
                    n += 1;
                    let row = n as u32;
                    let (c1, c2) = (at(&wb, &format!("D{row}")), at(&wb, &format!("E{row}")));
                    wb.set_formula(c1, &format!("=SUBTOTAL({},{refs})", 100 + f))
                        .unwrap();
                    wb.set_formula(c2, &format!("=AGGREGATE({f},1,{refs})"))
                        .unwrap();
                }
            }
            wb.full_recalc();
            for row in 2..n as u32 {
                let (c1, c2) = (at(&wb, &format!("D{row}")), at(&wb, &format!("E{row}")));
                match (wb.book().value(c1), wb.book().value(c2)) {
                    (Value::Number(x), Value::Number(y)) => {
                        assert_eq!(x.to_bits(), y.to_bits(), "row {row} round {round}")
                    }
                    (x, y) => assert_eq!(
                        format!("{x:?}"),
                        format!("{y:?}"),
                        "row {row} round {round}"
                    ),
                }
            }
        }
    }
}
