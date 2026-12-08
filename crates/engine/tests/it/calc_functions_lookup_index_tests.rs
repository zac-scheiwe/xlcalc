use xlcalc::Workbook;
use xlcalc_calc::workbook::CalcStats;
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

const COLS: u32 = 42;

fn check(wbs: &mut [Workbook; 3], rows: u32, what: &str, op: &dyn Fn(&mut Workbook) -> String) {
    let outs: Vec<String> = wbs.iter_mut().map(op).collect();
    assert_eq!(outs[0], outs[1], "report differs (scan) after {what}");
    assert_eq!(outs[0], outs[2], "report differs (copy) after {what}");
    let chain = wbs[0].debug_chain();
    assert_eq!(chain, wbs[1].debug_chain(), "chain (scan): {what}");
    assert_eq!(chain, wbs[2].debug_chain(), "chain (copy): {what}");
    let s = wbs[0].book().model.sheet_at(0).id;
    for r in 0..rows + 70 {
        for c in 0..COLS {
            let at = CellAddr::new(s, r, c);
            let x = wbs[0].book().value(at);
            for (k, w) in wbs.iter().enumerate().skip(1) {
                let y = w.book().value(at);
                assert!(
                    same(&x, &y),
                    "{r},{c} (arm {k}): {x:?} vs {y:?} after {what}"
                );
            }
        }
    }
}

fn key_cell(g: &mut Rng, r: u32) -> String {
    match (r, g.next(40)) {
        (0, _) => "1".into(),
        (_, 0) => "text".into(),
        (_, 1) => "=1/0".into(),
        (_, 2) => format!("{}", g.next(400)),

        (_, 3) => format!("=B{r}"),
        (_, 4 | 5) => format!("{}", r * 3),
        (_, 6) => format!("=\"k\"&C{}", r + 1),
        (_, 7) => "TRUE".into(),
        (_, 8..=18) => format!("=C{}*2+{}", r + 1, g.next(3)),
        _ => format!("=A{}+{}", r, 1 + g.next(3)),
    }
}

fn scenario(seed: u64, walk: bool) -> CalcStats {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0x51ed);
    let rows = 520 + g.next(60);
    let mk = |arm: usize| {
        let mut wb = Workbook::new();
        wb.settings_edit(|e| e.options().no_formula_index = arm == 1);
        wb.settings_edit(|e| e.options().no_clean_memo = arm == 1);
        wb.settings_edit(|e| e.options().no_fused_formulas = arm == 2);
        wb.settings_edit(|e| e.set_multi_threaded(!walk));
        wb.set_mode(CalcMode::Manual);
        wb
    };
    let mut wbs = [mk(0), mk(1), mk(2)];
    let s = wbs[0].book().model.sheet_at(0).id;
    let n = rows;
    let hrow = rows + 2;
    let a = format!("$A$1:$A${n}");
    let ab = format!("$A$1:$B${n}");
    let b = format!("$B$1:$B${n}");
    let hr = format!("$A${}:$AN${}", hrow + 1, hrow + 1);
    let hh = format!("$A${}:$AN${}", hrow + 1, hrow + 2);
    let put = |wbs: &mut [Workbook; 3], r: u32, c: u32, t: &str| {
        for w in wbs.iter_mut() {
            w.set_input(CellAddr::new(s, r, c), t).unwrap();
        }
    };
    for r in 0..rows {
        let t = key_cell(&mut g, r);
        put(&mut wbs, r, 0, &t);
        let t = match g.next(5) {
            0 => format!("=A{}*2", r + 1),
            1 => "text".to_string(),
            _ => format!("{}", g.next(50)),
        };
        put(&mut wbs, r, 1, &t);
        put(&mut wbs, r, 2, &format!("{}", g.next(120)));
    }
    for c in 0..40u32 {
        let t = if c == 0 || g.next(15) == 0 {
            format!("{}", g.next(10))
        } else {
            format!("={}{}+{}", col(c - 1), hrow + 1, 1 + g.next(5))
        };
        put(&mut wbs, hrow, c, &t);
        put(&mut wbs, hrow + 1, c, &format!("=C{}", c + 1));
    }

    for r in 0..40u32 {
        let t = match g.next(6) {
            0 => format!("=A{}", g.next(rows) + 1),
            1 => "k5".to_string(),
            2 => "text".to_string(),
            3 => format!("{}", g.next(300)),
            _ => format!("{}", g.next(rows * 2)),
        };
        put(&mut wbs, r, 6, &t);
        let r1 = r + 1;
        let f = [
            format!("=MATCH(G{r1},{a},0)"),
            format!("=VLOOKUP(G{r1},{ab},2,FALSE)"),
            format!("=XMATCH(G{r1},{a},0,1)"),
            format!("=XLOOKUP(G{r1},{a},{b},\"nf\",0,-1)"),
            format!("=COUNTIF({a},\">\"&G{r1})"),
            format!("=SUMIF({a},G{r1},{b})"),
            format!("=COUNTIFS({a},\"<=\"&G{r1},{b},\">10\")"),
            format!("=SUMIF({a},\"k*\",{b})+COUNTIF({a},\"t*\")"),
            format!("=MATCH(G{r1},{hr},0)"),
            format!("=HLOOKUP(G{r1},{hh},2,FALSE)"),
            format!("=XMATCH(G{r1},{hr},0,-1)"),
        ];
        for (i, f) in f.iter().enumerate() {
            put(&mut wbs, r, 8 + i as u32, f);
        }
    }

    if seed.is_multiple_of(4) {
        put(&mut wbs, 7, 0, &format!("=MATCH(G3,{a},0)"));
    }

    if seed % 4 == 1 {
        put(&mut wbs, 8, 0, "=I3+1");
        put(&mut wbs, 20, 0, &format!("=SUMIF({a},G5,{b})"));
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
    let mut extra = 0u32;
    for k in 0..40 {
        let r = g.next(rows);
        match g.next(14) {
            0 | 1 => {
                let at = CellAddr::new(s, r, 2);
                let v = g.next(150) as f64;
                check(&mut wbs, rows + extra, &format!("{k} C {r} {v}"), &|w| {
                    rep(&w.set_value(at, Value::Number(v)))
                });
            }
            2 => {
                let at = CellAddr::new(s, r, 2);
                check(&mut wbs, rows + extra, &format!("{k} C same {r}"), &|w| {
                    let v = w.book().value(at);
                    rep(&w.set_value(at, v))
                });
            }
            3 | 4 => {
                let at = CellAddr::new(s, r, 0);
                let t = key_cell(&mut g, r);
                check(&mut wbs, rows + extra, &format!("{k} A {r} {t}"), &|w| {
                    w.set_input(at, &t).map(|r| rep(&r)).unwrap_or_default()
                });
            }
            5 => {
                let at = CellAddr::new(s, g.next(40), 6);
                let t = if g.next(2) == 0 {
                    format!("{}", g.next(rows * 2))
                } else {
                    format!("=A{}", g.next(rows) + 1)
                };
                check(&mut wbs, rows + extra, &format!("{k} G {t}"), &|w| {
                    w.set_input(at, &t).map(|r| rep(&r)).unwrap_or_default()
                });
            }
            6 => {
                let at = CellAddr::new(s, r, g.next(2));
                check(&mut wbs, rows + extra, &format!("{k} clear {at:?}"), &|w| {
                    rep(&w.clear(at))
                });
            }
            7 => check(&mut wbs, rows + extra, &format!("{k} recalc"), &|w| {
                rep(&w.recalc())
            }),
            8 => check(&mut wbs, rows + extra, &format!("{k} full"), &|w| {
                rep(&w.full_recalc())
            }),
            9 => {
                let at = 1 + g.next(rows - 2);
                extra += 1;
                check(&mut wbs, rows + extra, &format!("{k} insert {at}"), &|w| {
                    w.insert_rows(s, at, 1).map(|r| rep(&r)).unwrap_or_default()
                });
            }
            10 => {
                let at = 1 + g.next(rows - 2);
                check(&mut wbs, rows + extra, &format!("{k} delete {at}"), &|w| {
                    w.delete_rows(s, at, 1).map(|r| rep(&r)).unwrap_or_default()
                });
            }
            11 => {
                let c = if g.next(2) == 0 { 0 } else { 3 };
                let at = CellAddr::new(s, r, c);
                check(&mut wbs, rows + extra, &format!("{k} spill {at:?}"), &|w| {
                    w.set_input(at, "=SEQUENCE(3)")
                        .map(|r| rep(&r))
                        .unwrap_or_default()
                });
            }
            12 => {
                let at = CellAddr::new(s, r, 2);
                let v = g.next(150) as f64;
                let new = CellAddr::new(s, 40 + g.next(5), 8 + g.next(4));
                let f = [
                    format!("=MATCH(G{},{a},0)", g.next(40) + 1),
                    format!("=XMATCH(G{},{a},0,1)", g.next(40) + 1),
                    format!("=SUMIF({a},G{},{b})", g.next(40) + 1),
                    format!("=COUNTIF({a},\">\"&G{})", g.next(40) + 1),
                ];
                let f = &f[g.next(4) as usize];
                check(
                    &mut wbs,
                    rows + extra,
                    &format!("{k} stale {r} {f}"),
                    &|w| {
                        let mode = w.book().model.settings.mode;

                        w.set_mode(CalcMode::Automatic);
                        let mut out = w
                            .set_input(CellAddr::new(s, at.row, 0), &format!("=C{}*3", at.row + 1))
                            .map(|r| rep(&r))
                            .unwrap_or_default();
                        w.set_mode(CalcMode::Manual);
                        out += &rep(&w.set_value(at, Value::Number(v)));
                        out += &w.set_input(new, f).map(|r| rep(&r)).unwrap_or_default();
                        w.set_mode(mode);
                        out
                    },
                );
            }
            _ => {
                let at = CellAddr::new(s, r, 1);
                let t = format!("{}", g.next(50));
                check(&mut wbs, rows + extra, &format!("{k} B {t}"), &|w| {
                    w.set_input(at, &t).map(|r| rep(&r)).unwrap_or_default()
                });
            }
        }
    }
    check(&mut wbs, rows + extra, "final", &|w| rep(&w.full_recalc()));

    let mut total = CalcStats::default();
    for w in &wbs {
        total.add(&w.book().calc.stats);
    }
    total
}

#[test]
fn indexes_over_formula_lines_match_the_scan() {
    let (mut hits, mut memo, mut builds) = (0, 0, 0);
    for seed in 0..10 {
        let st = scenario(seed, seed % 2 == 0);
        hits += st.formula_index_hits;
        memo += st.memo_hits;
        builds += st.formula_builds;
    }
    assert!(
        hits > 1_000,
        "lookups answered from a formula index: {hits}"
    );
    assert!(memo > 5_000, "calculated-line memo hits: {memo}");
    assert!(builds > 5, "criteria indexes built over formulas: {builds}");
}

fn stale_scenario(walk: bool) {
    let rows = 600u32;
    let mk = |arm: usize| {
        let mut wb = Workbook::new();
        wb.settings_edit(|e| e.options().no_formula_index = arm == 1);
        wb.settings_edit(|e| e.options().no_clean_memo = arm == 1);
        wb.settings_edit(|e| e.options().no_fused_formulas = arm == 2);
        wb.settings_edit(|e| e.set_multi_threaded(!walk));
        wb
    };
    let mut wbs = [mk(0), mk(1), mk(2)];
    let s = wbs[0].book().model.sheet_at(0).id;
    let a = format!("$A$1:$A${rows}");
    let b = format!("$B$1:$B${rows}");
    let put = |wbs: &mut [Workbook; 3], r: u32, c: u32, t: &str| {
        for w in wbs.iter_mut() {
            w.set_input(CellAddr::new(s, r, c), t).unwrap();
        }
    };
    for r in 0..rows {
        put(&mut wbs, r, 2, &format!("{}", r + 1));
        put(&mut wbs, r, 0, &format!("=C{}*2", r + 1));
        put(&mut wbs, r, 1, &format!("{}", r % 7));
    }
    for r in 0..30u32 {
        put(&mut wbs, r, 6, &format!("{}", 2 * (r + 5)));
        put(&mut wbs, r, 8, &format!("=MATCH(G{},{a},0)", r + 1));
        put(&mut wbs, r, 9, &format!("=SUMIF({a},G{},{b})", r + 1));
    }
    check(&mut wbs, rows, "full", &|w| rep(&w.full_recalc()));
    for k in 0..4u32 {
        check(&mut wbs, rows, &format!("stale {k}"), &|w| {
            w.set_mode(CalcMode::Manual);
            let v = Value::Number(1000.0 + k as f64);
            let mut out = rep(&w.set_value(CellAddr::new(s, 3 + k, 2), v));
            let f = format!("=MATCH(G{},{a},0)", k + 1);
            out += &w
                .set_input(CellAddr::new(s, 40 + k, 8), &f)
                .map(|r| rep(&r))
                .unwrap_or_default();
            let f = format!("=SUMIF({a},G{},{b})", k + 1);
            out += &w
                .set_input(CellAddr::new(s, 40 + k, 9), &f)
                .map(|r| rep(&r))
                .unwrap_or_default();
            out += &rep(&w.recalc());
            w.set_mode(CalcMode::Automatic);
            out
        });
    }

    for k in 0..6u32 {
        check(&mut wbs, rows, &format!("edit {k}"), &|w| {
            let v = if k % 2 == 0 {
                2.0 * (k + 9) as f64
            } else {
                100.0 + k as f64
            };
            let at = CellAddr::new(s, 10 + k, 2);
            let v = if k % 2 == 0 {
                Value::Number((11 + k) as f64)
            } else {
                Value::Number(v)
            };
            rep(&w.set_value(at, v))
        });
    }
}

#[test]
fn dirtied_keys_are_not_served_from_the_memo() {
    stale_scenario(false);
    stale_scenario(true);
}

fn approx_scenario(seed: u64, walk: bool) -> u64 {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0xa99);
    let rows = 90 + g.next(60);
    let mk = |cache: bool| {
        let mut wb = Workbook::new();
        wb.settings_edit(|e| e.options().no_plain_lookup_args = !cache);
        wb.settings_edit(|e| e.set_multi_threaded(!walk));
        wb.set_mode(CalcMode::Manual);
        wb
    };
    let mut wbs = [mk(true), mk(false)];
    let s = wbs[0].book().model.sheet_at(0).id;
    let hrow = rows + 2;
    let a = format!("$A$1:$A${rows}");
    let ab = format!("$A$1:$B${rows}");
    let hr = format!("$A${}:$CB${}", hrow + 1, hrow + 1);
    let hh = format!("$A${}:$CB${}", hrow + 1, hrow + 2);
    let put = |wbs: &mut [Workbook; 2], r: u32, c: u32, t: &str| {
        for w in wbs.iter_mut() {
            w.set_input(CellAddr::new(s, r, c), t).unwrap();
        }
    };
    let cell = |g: &mut Rng, r: u32| -> String {
        match g.next(30) {
            0 => "text".into(),
            1 => "=1/0".into(),
            2 => "TRUE".into(),
            3 => String::new(),
            4 => format!("{}", g.next(rows * 3) as f64 / 2.0),
            5 | 6 => format!("=C{}*2", r + 1),
            7 => format!("=C{}", r + 1),
            8 => "-0".into(),
            _ => format!("{}", r * 2 + g.next(3)),
        }
    };
    for r in 0..rows {
        let t = cell(&mut g, r);
        if !t.is_empty() {
            put(&mut wbs, r, 0, &t);
        }
        put(&mut wbs, r, 1, &format!("{}", g.next(500)));
        put(&mut wbs, r, 2, &format!("{}", g.next(rows)));
    }
    for c in 0..80u32 {
        let t = match g.next(25) {
            0 => "text".to_string(),
            1 => format!("=C{}", c + 1),
            _ => format!("{}", c * 2 + g.next(2)),
        };
        put(&mut wbs, hrow, c, &t);
        put(&mut wbs, hrow + 1, c, &format!("{}", g.next(100)));
    }
    for r in 0..40u32 {
        let t = match g.next(5) {
            0 => format!("=A{}", g.next(rows) + 1),
            1 => format!("{}.5", g.next(rows * 2)),
            2 => "-3".to_string(),
            _ => format!("{}", g.next(rows * 2 + 8)),
        };
        put(&mut wbs, r, 6, &t);
        let r1 = r + 1;
        let f = [
            format!("=MATCH(G{r1},{a},1)"),
            format!("=VLOOKUP(G{r1},{ab},2)"),
            format!("=VLOOKUP(G{r1},{ab},2,TRUE)"),
            format!("=MATCH(G{r1},{hr},1)"),
            format!("=HLOOKUP(G{r1},{hh},2,TRUE)"),
            format!("=MATCH(G{r1},{a},-1)"),
            format!("=MATCH(G{r1},{a})"),
        ];
        for (i, f) in f.iter().enumerate() {
            put(&mut wbs, r, 8 + i as u32, f);
        }
    }
    check2(&mut wbs, rows, "full", &|w| {
        w.set_mode(CalcMode::Automatic);
        let r = rep(&w.full_recalc());
        w.set_mode(if seed.is_multiple_of(3) {
            CalcMode::Manual
        } else {
            CalcMode::Automatic
        });
        r
    });
    let mut extra = 0u32;
    for k in 0..40 {
        let r = g.next(rows);
        match g.next(12) {
            0..=2 => {
                let t = cell(&mut g, r);
                let at = CellAddr::new(s, r, 0);
                check2(&mut wbs, rows + extra, &format!("{k} A {r} {t}"), &|w| {
                    if t.is_empty() {
                        rep(&w.clear(at))
                    } else {
                        w.set_input(at, &t).map(|r| rep(&r)).unwrap_or_default()
                    }
                });
            }
            3 => {
                let at = CellAddr::new(s, r, 2);
                let v = g.next(rows) as f64;
                check2(&mut wbs, rows + extra, &format!("{k} C {r} {v}"), &|w| {
                    rep(&w.set_value(at, Value::Number(v)))
                });
            }
            4 => {
                let at = CellAddr::new(s, r, 2);
                check2(&mut wbs, rows + extra, &format!("{k} C same {r}"), &|w| {
                    let v = w.book().value(at);
                    rep(&w.set_value(at, v))
                });
            }
            5 => {
                let at = CellAddr::new(s, hrow, g.next(80));
                let t = format!("{}", g.next(170));
                check2(&mut wbs, rows + extra, &format!("{k} H {t}"), &|w| {
                    w.set_input(at, &t).map(|r| rep(&r)).unwrap_or_default()
                });
            }
            6 => {
                let at = CellAddr::new(s, g.next(40), 6);
                let t = format!("{}", g.next(rows * 2) as f64 / 2.0);
                check2(&mut wbs, rows + extra, &format!("{k} G {t}"), &|w| {
                    w.set_input(at, &t).map(|r| rep(&r)).unwrap_or_default()
                });
            }
            7 => check2(&mut wbs, rows + extra, &format!("{k} recalc"), &|w| {
                rep(&w.recalc())
            }),
            8 => check2(&mut wbs, rows + extra, &format!("{k} full"), &|w| {
                rep(&w.full_recalc())
            }),
            9 => {
                let at = 1 + g.next(rows - 2);
                extra += 1;
                check2(&mut wbs, rows + extra, &format!("{k} insert {at}"), &|w| {
                    w.insert_rows(s, at, 1).map(|r| rep(&r)).unwrap_or_default()
                });
            }
            10 => {
                let at = 1 + g.next(rows - 2);
                check2(&mut wbs, rows + extra, &format!("{k} delete {at}"), &|w| {
                    w.delete_rows(s, at, 1).map(|r| rep(&r)).unwrap_or_default()
                });
            }
            _ => {
                let at = CellAddr::new(s, r, 0);
                check2(&mut wbs, rows + extra, &format!("{k} spill {at:?}"), &|w| {
                    w.set_input(at, "=SEQUENCE(3)")
                        .map(|r| rep(&r))
                        .unwrap_or_default()
                });
            }
        }
    }
    check2(&mut wbs, rows + extra, "final", &|w| rep(&w.full_recalc()));
    wbs[0].book().calc.stats.plain_lookup_hits
}

fn check2(wbs: &mut [Workbook; 2], rows: u32, what: &str, op: &dyn Fn(&mut Workbook) -> String) {
    let outs: Vec<String> = wbs.iter_mut().map(op).collect();
    assert_eq!(outs[0], outs[1], "report differs after {what}");
    assert_eq!(wbs[0].debug_chain(), wbs[1].debug_chain(), "chain: {what}");
    let s = wbs[0].book().model.sheet_at(0).id;
    for r in 0..rows + 70 {
        for c in 0..16 {
            let at = CellAddr::new(s, r, c);
            let (x, y) = (wbs[0].book().value(at), wbs[1].book().value(at));
            assert!(same(&x, &y), "{r},{c}: {x:?} vs {y:?} after {what}");
        }
    }
}

#[test]
fn plain_argument_lookups_match_the_lifted_path() {
    let hits: u64 = (0..24)
        .map(|seed| approx_scenario(seed, seed % 2 == 0))
        .sum();
    assert!(hits > 5_000, "lookups on the plain-arguments path: {hits}");
}
