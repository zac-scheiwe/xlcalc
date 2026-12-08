#[cfg(test)]
mod report_tests {
    use std::sync::{Arc, Mutex};
    use xlcalc::Workbook;
    use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
    use xlcalc_calc::workbook::CalcOptions;
    use xlcalc_core::address::{CellAddr, Rect};
    use xlcalc_core::Value;
    use xlcalc_model::workbook::CalcMode;

    #[derive(Default)]
    struct Host {
        log: Mutex<Vec<String>>,
    }

    impl xlcalc_model::workbook::HostNames for Host {}
    impl FunctionHost for Host {
        fn signature(&self, name: &str) -> Option<Signature> {
            matches!(name, "UL").then(|| Signature {
                params: vec![ParamKind::Value],
                rest: ParamKind::Value,
                volatile: false,
            })
        }

        fn call(
            &self,
            name: &str,
            args: &[Arg],
            _cx: &mut CallContext<'_>,
        ) -> Result<Value, RuntimeError> {
            match args.first() {
                Some(Arg::Value(Value::Number(n))) => {
                    self.log.lock().unwrap().push(format!("{name} {n}"));
                    Ok(Value::Number(n + 0.5))
                }
                _ => Err(RuntimeError),
            }
        }
    }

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

    fn rep(r: &xlcalc_model::workbook::RecalcReport) -> String {
        format!(
            "n={} changed={:?} circ={:?} sheets={:?}",
            r.evaluations, r.changed, r.circular, r.sheets
        )
    }

    fn state(w: &Workbook, host: Option<&Host>) -> String {
        let st = &w.book().calc.state;
        let calls = host.map(|h| std::mem::take(&mut *h.log.lock().unwrap()));
        format!(
            "dirty={:?} entered={:?} calls={calls:?}",
            st.dirty_list, st.entered
        )
    }

    fn same(x: &Value, y: &Value) -> bool {
        match (x, y) {
            (Value::Number(p), Value::Number(q)) => p.to_bits() == q.to_bits(),
            _ => format!("{x:?}") == format!("{y:?}"),
        }
    }

    fn check(
        wbs: &mut [Workbook; 2],
        hosts: &[Option<Arc<Host>>; 2],
        what: &str,
        op: &dyn Fn(&mut Workbook) -> String,
    ) {
        let outs: Vec<String> = wbs.iter_mut().map(op).collect();
        assert_eq!(outs[0], outs[1], "report differs after {what}");
        let states: Vec<String> = (0..2)
            .map(|i| state(&wbs[i], hosts[i].as_deref()))
            .collect();
        assert_eq!(states[0], states[1], "state differs after {what}");
        assert_eq!(wbs[0].debug_chain(), wbs[1].debug_chain(), "chain: {what}");
        let s = wbs[0].book().model.sheet_at(0).id;
        for r in 0..45 {
            for c in 0..14 {
                let at = CellAddr::new(s, r, c);
                let (x, y) = (wbs[0].book().value(at), wbs[1].book().value(at));
                assert!(same(&x, &y), "{r},{c}: {x:?} vs {y:?} after {what}");
            }
        }
    }

    fn scenario(
        seed: u64,
        threads: bool,
        arm: fn(&mut CalcOptions, bool),
        extras: bool,
    ) -> (u64, u64) {
        let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0xd7a);
        let hosts: [Option<Arc<Host>>; 2] =
            std::array::from_fn(|_| extras.then(|| Arc::new(Host::default())));
        let mk = |reference: bool| {
            let mut wb = Workbook::new();
            wb.settings_edit(|e| arm(e.options(), reference));
            wb.settings_edit(|e| e.set_multi_threaded(threads));
            let host = hosts[usize::from(reference)].clone();
            if let Some(h) = host {
                wb.set_function_host(Some(h));
            }
            wb.set_mode(CalcMode::Manual);
            wb
        };
        let mut wbs = [mk(false), mk(true)];
        let s = wbs[0].book().model.sheet_at(0).id;
        let at = |r: u32, c: u32| CellAddr::new(s, r, c);
        let put = |wbs: &mut [Workbook; 2], r: u32, c: u32, t: &str| {
            for w in wbs.iter_mut() {
                w.set_input(at(r, c), t).unwrap();
            }
        };
        let n = 6 + g.next(25);

        put(&mut wbs, 0, 0, "1");
        put(&mut wbs, 0, 1, "2");
        for r in 1..n {
            let f = match g.next(if extras { 9 } else { 4 }) {
                0 => format!("=A{r}*1.0001+A1"),
                1 => format!("=IF(A{r}>50,A{r}-3,A{r}+A1)"),
                2 => format!("=A{r}+1"),
                3 => format!("=A{r}*2-A1"),
                4 => format!("=UL(A{r})+A1"),
                5 => format!("=A{r}+RAND()*0"),
                6 => format!("=OFFSET(A{r},0,0)+A1"),
                7 => format!("=INDEX(SEQUENCE(2,1,A{r}),1)"),
                _ => format!("=A{r}*0.5+UL(A1)"),
            };
            put(&mut wbs, r, 0, &f);
            put(&mut wbs, r, 1, &format!("=B{}+A{}*0.5+B1", r, r + 1));
        }
        let last = n;

        let k1 = 2 + g.next(8);
        put(&mut wbs, 0, 5, &format!("=A{last}"));
        put(&mut wbs, 0, 6, &format!("=A{last}*2+B{last}"));
        for r in 0..k1 {
            put(&mut wbs, 1 + r, 4, &format!("{}", g.next(40)));
        }
        let a = Some(at(0, 0));
        let b = Some(at(0, 1));
        let t1 = (Rect::new(0, 4, k1, 6), None, a);

        let k2 = 2 + g.next(6);
        put(&mut wbs, 21, 4, &format!("=B{last}"));
        put(&mut wbs, 22, 4, &format!("=A{last}+B{last}"));
        for c in 0..k2 {
            put(&mut wbs, 20, 5 + c, &format!("{}", g.next(30)));
        }
        let t2 = (Rect::new(20, 4, 22, 4 + k2), b, None);

        let k3 = 2 + g.next(4);
        put(&mut wbs, 30, 4, &format!("=A{last}-B{last}"));
        for c in 0..k3 {
            put(&mut wbs, 30, 5 + c, &format!("{}", g.next(20)));
            put(&mut wbs, 31 + c, 4, &format!("{}", g.next(20)));
        }
        let t3 = (Rect::new(30, 4, 30 + k3, 4 + k3), b, a);
        let mut tables = Vec::new();
        for t in [t1, t2, t3] {
            if g.next(4) != 0 {
                tables.push(t);
            }
        }
        for (rect, ri, ci) in &tables {
            for w in wbs.iter_mut() {
                w.add_data_table(s, *rect, *ri, *ci).unwrap();
            }
        }

        put(&mut wbs, 40, 5, "=SUM(F2:G10)");
        put(&mut wbs, 40, 6, &format!("=A{last}+F2"));
        if extras && g.next(3) == 0 {
            put(&mut wbs, 42, 9, "=SEQUENCE(MAX(1,MIN(3,A1)))+A1");
        }
        check(&mut wbs, &hosts, "setup", &|w| rep(&w.full_recalc()));
        for k in 0..30u32 {
            match g.next(9) {
                0 | 1 => {
                    let v = g.next(60) as f64 / 4.0;
                    check(&mut wbs, &hosts, &format!("{k} A1 {v}"), &|w| {
                        rep(&w.set_value(at(0, 0), Value::Number(v)))
                    });
                }
                2 => {
                    let v = g.next(60) as f64 / 4.0;
                    check(&mut wbs, &hosts, &format!("{k} B1 {v}"), &|w| {
                        rep(&w.set_value(at(0, 1), Value::Number(v)))
                    });
                }
                3 => {
                    let v = g.next(50) as f64;
                    let cells = [(1 + g.next(k1), 4), (20, 5 + g.next(k2)), (30, 5)];
                    let (r, c) = cells[g.next(3) as usize];
                    check(&mut wbs, &hosts, &format!("{k} header {r},{c}"), &|w| {
                        rep(&w.set_value(at(r, c), Value::Number(v)))
                    });
                }
                4 => {
                    let r = 1 + g.next(n - 1);
                    let t = format!("=A{r}*{}+A1", 1 + g.next(3));
                    check(&mut wbs, &hosts, &format!("{k} chain {r}"), &|w| {
                        w.set_input(at(r, 0), &t)
                            .map(|r| rep(&r))
                            .unwrap_or_default()
                    });
                }
                5 => {
                    let v = wbs[0].book().value(at(0, 0));
                    check(&mut wbs, &hosts, &format!("{k} same"), &|w| {
                        rep(&w.set_value(at(0, 0), v.clone()))
                    });
                }
                6 => check(&mut wbs, &hosts, &format!("{k} recalc"), &|w| {
                    rep(&w.recalc())
                }),
                7 => check(&mut wbs, &hosts, &format!("{k} full"), &|w| {
                    rep(&w.full_recalc())
                }),
                _ => check(&mut wbs, &hosts, &format!("{k} auto"), &|w| {
                    let mode = w.book().model.settings.mode;
                    w.set_mode(CalcMode::Automatic);
                    let out = rep(&w.set_value(at(0, 0), Value::Number((k * 7 % 13) as f64 + 0.5)));
                    w.set_mode(mode);
                    out
                }),
            }
        }
        let replays = |w: &Workbook| w.book().calc.stats.table_replays;
        (replays(&wbs[0]), replays(&wbs[1]))
    }

    #[test]
    fn table_reports_match_the_pass_by_pass_dedup() {
        for seed in 0..40 {
            scenario(seed, seed % 2 == 0, |o, r| o.legacy_table_report = r, false);
        }
    }

    #[test]
    fn table_mark_replay_matches_marking_each_row() {
        let (mut replays, mut with_extras) = (0, 0);
        for seed in 0..60 {
            let extras = seed % 3 != 0;
            let (n, reference) =
                scenario(seed, seed % 2 == 0, |o, r| o.no_table_replay = r, extras);
            assert_eq!(reference, 0);
            replays += n;
            with_extras += if extras { n } else { 0 };
        }
        assert!(
            replays > 500 && with_extras > 100,
            "{replays} / {with_extras}"
        );
    }
}
