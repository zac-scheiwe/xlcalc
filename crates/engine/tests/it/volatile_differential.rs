use std::sync::{Arc, Mutex};

use xlcalc::Workbook;
use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::CalcMode;
use xlcalc_model::workbook::RecalcReport;

#[derive(Default)]
struct Host {
    log: Mutex<Vec<String>>,
}

impl xlcalc_model::workbook::HostNames for Host {}
impl FunctionHost for Host {
    fn signature(&self, name: &str) -> Option<Signature> {
        matches!(name, "DOUBLEIT").then(|| Signature {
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
                Ok(Value::Number(n * 2.0))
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

const COLS: u32 = 8;

fn dump(wb: &Workbook, s: SheetId, rows: u32) -> String {
    let mut out = String::new();
    for r in 0..rows {
        for c in 0..COLS {
            match wb.book().value(CellAddr::new(s, r, c)) {
                Value::Number(n) => out.push_str(&format!("{:016x} ", n.to_bits())),
                v => out.push_str(&format!("{v:?} ")),
            }
        }
        out.push('\n');
    }
    out
}

fn formula(g: &mut Rng, kind: u32, r: u32, n: u32) -> String {
    let row = r + 1;
    let other = g.next(n) + 1;
    match kind {
        0 => format!("=A{row}*RAND()"),
        1 => "=RAND()".into(),
        2 => format!("=TODAY()+A{row}"),
        3 => format!("=IF(NOW()>A{row},1,0)"),
        4 => format!("=RANDBETWEEN(1,{})+A{row}", 2 + g.next(50)),
        5 => format!("=OFFSET(A{row},{},0)", g.next(5) as i32 - 2),
        6 => format!("=INDIRECT(\"A{other}\")+1"),
        7 => format!("=DOUBLEIT(A{row})+RAND()"),

        100 => format!("=A{row}+RAND()*0.5"),

        101 => "=TODAY()".into(),
        102 => format!("=RAND()*{}", 1 + g.next(20)),
        103 => format!("=NOW()-{}", g.next(3)),
        8 => format!("=IF(A{row}>5,RAND(),0)"),
        9 => format!("=A{row}+RAND()+RAND()"),
        10 => format!("=B{row}+C{row}"),
        11 => format!("=A{row}*2+1"),
        12 => "=RANDBETWEEN(5,1)".to_string(),
        13 => format!("=SUM(OFFSET(A{row},0,0,{},1))", 1 + g.next(4)),
        14 => format!("=C{other}+RAND()"),
        15 => format!("=NOW()-NOW()+A{row}"),
        16 => format!("=INDIRECT(\"C{other}\")*2"),

        17 => format!("=OFFSET(A{row},0,{})+1", 1 + g.next(COLS - 1)),

        104 => format!("=IF(TODAY()>=A{row},RAND(),2)"),
        105 => format!("=A{row}-A{row}*0.1+NOW()"),
        106 => format!("=(A{row}+RAND())"),
        107 => format!("=NOW()>A{row}"),
        108 => format!("=A{row}/A{other}*RAND()"),
        109 => format!("=IF(A{row}/A{other}>1,1,0)+TODAY()"),
        110 => format!("=A{row}^RAND()-1"),
        111 => format!("=Z{row}+TODAY()"),
        112 => format!("=IF(NOW()<A{row},TODAY(),NOW()-1)"),
        113 => format!("=A{row}*A{other}+RAND()"),
        114 => format!("=C{row}+NOW()"),
        115 => "=IF(RAND()>0.5,RAND(),RAND()*2)".into(),
        116 => format!("=A{row}-A{row}+TODAY()-TODAY()"),
        117 => format!("=IF(A{row}=A{other},NOW(),1)*RAND()"),
        118 => "=TODAY()+$A$1".into(),

        119 => format!("=Sheet2!A{row}*RAND()"),
        120 => format!("=Sheet2!B{other}+TODAY()"),
        121 => format!("=OFFSET(A{row},{},0)+RAND()", g.next(5) as i32 - 2),
        122 => format!("=OFFSET(A{row},0,{})*2", 1 + g.next(COLS - 1)),
        123 => format!("=OFFSET(Sheet2!A{row},0,{})+NOW()", g.next(2)),
        124 => format!("=IF(OFFSET(B{row},-1,0)>Sheet2!A{row},1,0)"),
        125 => format!("=OFFSET(A{row},{},0)", [200, -129, 127][g.next(3) as usize]),
        126 => format!("=OFFSET(C{other},0,-2)-Sheet2!B{row}"),
        127 => format!("=Sheet2!A{row}>NOW()"),
        _ => format!("=A{row}+1"),
    }
}

#[derive(Clone, Copy, Default)]
struct Arm {
    legacy: bool,

    fresh: bool,

    one_thread: bool,

    no_128: bool,

    lists: bool,

    no_kernel: bool,

    kernel_mix: bool,

    no_164: bool,

    stamps: bool,
}

fn dump_stamps(wb: &Workbook, s: SheetId, rows: u32) -> String {
    let mut out = format!("stores={} ", wb.book().calc.state.stores);
    for r in 0..rows {
        for c in 0..COLS {
            if let Some(g) = wb.book().model.formula_at(CellAddr::new(s, r, c)) {
                let h = wb.book().model.hot(g);
                out.push_str(&format!(
                    "{}/{}/{} ",
                    wb.book().model.formula(g).stored,
                    h.dirty,
                    h.seq
                ));
            }
        }
        out.push('\n');
    }
    out
}

fn script_arm(seed: u64, mode: CalcMode, arm: Arm) -> (Vec<String>, Vec<String>) {
    let Arm { legacy, fresh, .. } = arm;
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0x7a11);
    let nohost = seed.is_multiple_of(2);
    let pick = |g: &mut Rng, m: u32| {
        let k = g.next(m);
        if nohost && (k == 7 || k == 12) {
            100
        } else {
            k
        }
    };
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.options().legacy_sched = legacy);
    wb.settings_edit(|e| e.options().no_fresh_marks = !fresh);
    wb.settings_edit(|e| e.options().no_serial_bulk_mark = arm.no_128);
    wb.settings_edit(|e| e.options().no_dense_sort = arm.no_128);
    wb.settings_edit(|e| e.options().no_vol_kernel = arm.no_kernel);
    wb.settings_edit(|e| e.options().no_vol_164 = arm.no_164);
    if arm.one_thread {
        wb.settings_edit(|e| e.set_threads(1));
    }
    wb.seed_random(seed + 1);

    wb.set_fixed_now(Some(46000.25 + seed as f64));

    wb.recalc();
    let host = Arc::new(Host::default());

    wb.settings_edit(|e| e.options().no_mtr = true);
    wb.set_function_host(Some(host.clone()));
    wb.set_mode(CalcMode::Manual);
    let s = wb.model().sheet_at(0).id;
    let n = 2600 + g.next(900);
    let mut trace = Vec::new();

    let s2 = if arm.kernel_mix {
        let s2 = wb.add_sheet("Sheet2").unwrap();
        for r in 0..n {
            let v = match g.next(30) {
                0 => Value::from("t"),
                1 => Value::Blank,
                _ => Value::Number(g.next(12) as f64 * 0.5),
            };
            wb.set_value(CellAddr::new(s2, r, 0), v);
            let f = match g.next(3) {
                0 => format!("=A{}*2", r + 1),
                1 => format!("=A{}+RAND()", r + 1),
                _ => format!("=Sheet1!B{}+1", r + 1),
            };
            wb.set_formula(CellAddr::new(s2, r, 1), &f).unwrap();
        }
        Some(s2)
    } else {
        None
    };
    for r in 0..n {
        let v = match g.next(40) {
            0 if arm.kernel_mix => Value::from("t"),
            1 if arm.kernel_mix => Value::Error(xlcalc_core::XlError::NA),
            2 if arm.kernel_mix => Value::Blank,
            _ => Value::Number(g.next(12) as f64 * 0.5),
        };
        wb.set_value(CellAddr::new(s, r, 0), v);
    }
    let heavy = g.next(3);

    let alone = seed % 3 == 2 && !arm.kernel_mix;
    let unread = [0, 2, 3, 5, 6, 9, 11, 15, 100, 13, 1, 101, 102, 103];
    let kmix = [
        0, 2, 3, 9, 15, 100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 113, 114,
        115, 116, 117, 118, 4, 11, 119, 120, 121, 122, 123, 124, 125, 126, 127,
    ];
    for c in 1..COLS {
        for r in 0..n {
            let kind = match (c, heavy) {
                _ if arm.kernel_mix => kmix[g.next(kmix.len() as u32) as usize],
                _ if alone && g.next(3000) == 0 => [1, 4, 7, 8, 12][g.next(5) as usize],
                _ if alone => unread[g.next(unread.len() as u32) as usize],
                (1, _) => g.next(2),
                (2, 0) => 2 + g.next(2),
                (2, _) => pick(&mut g, 19),
                (3, 1) => 5 + g.next(2),
                _ => pick(&mut g, 19),
            };
            let f = formula(&mut g, kind, r, n);
            wb.set_formula(CellAddr::new(s, r, c), &f)
                .unwrap_or_else(|e| panic!("{f}: {e}"));
        }
    }
    let note = |wb: &Workbook, trace: &mut Vec<String>, what: &str, r: &RecalcReport| {
        trace.push(format!(
            "{what}: n={} changed={:?} circ={:?} sheets={:?}",
            r.evaluations, r.changed, r.circular, r.sheets
        ));
        if arm.lists {
            let st = &wb.book().calc.state;
            let mut settled: Vec<_> = st.settled.iter().copied().collect();
            settled.sort_unstable();
            trace.push(format!(
                "dirty={:?} entered={:?} settled={settled:?}",
                st.dirty_list, st.entered
            ));
        }
        trace.push(wb.debug_chain_keys());
        trace.push(dump(wb, s, n));
        if let Some(s2) = s2 {
            trace.push(dump(wb, s2, n));
        }
        if arm.stamps {
            trace.push(dump_stamps(wb, s, n));
            if let Some(s2) = s2 {
                trace.push(dump_stamps(wb, s2, n));
            }
        }
    };
    wb.set_mode(mode);
    let r = wb.full_recalc();
    note(&wb, &mut trace, "full", &r);
    for step in 0..6 {
        let r = match step % 3 {
            0 => wb.set_value(
                CellAddr::new(s2.filter(|_| g.next(2) == 0).unwrap_or(s), g.next(n), 0),
                Value::Number(g.next(40) as f64),
            ),
            1 => {
                let (r, c) = (g.next(n), 1 + g.next(COLS - 1));
                let kind = if arm.kernel_mix {
                    kmix[g.next(kmix.len() as u32) as usize]
                } else if alone {
                    unread[g.next(unread.len() as u32) as usize]
                } else {
                    pick(&mut g, 19)
                };
                let f = formula(&mut g, kind, r, n);
                wb.set_input(CellAddr::new(s, r, c), &f).unwrap_or_default()
            }
            _ => wb.full_recalc(),
        };
        note(&wb, &mut trace, &format!("step {step}"), &r);
        if mode == CalcMode::Manual {
            let r = wb.recalc();
            note(&wb, &mut trace, &format!("recalc {step}"), &r);
        }
    }

    if alone && arm.one_thread && !arm.no_128 {
        let st = &wb.book().calc.stats;
        assert!(
            st.vol_marked_together > 0,
            "seed {seed}: no volatile formula marked together at one thread"
        );
    }
    if alone && !legacy && !arm.one_thread {
        let st = &wb.book().calc.stats;
        assert!(
            st.vol_marked_together > 0 && st.ahead_run_stores > 0 && st.ahead_fast > 0,
            "seed {seed}: the paths under test did not run ({} marked together, {} stored in runs,              {} by the fast lane)",
            st.vol_marked_together,
            st.ahead_run_stores,
            st.ahead_fast
        );
    }

    if alone && fresh && !legacy {
        let st = &wb.book().calc.stats;
        assert!(
            st.vol_fresh_skipped > 0,
            "seed {seed}: no volatile marking was skipped after a full recalculation's marking"
        );
    }
    if alone && !legacy && !arm.no_128 {
        let st = &wb.book().calc.stats;
        assert!(
            st.dense_sorts > 0,
            "seed {seed}: no dirty list sorted densely"
        );
    }
    if arm.kernel_mix && !arm.no_kernel && !arm.one_thread {
        let st = &wb.book().calc.stats;
        assert!(
            st.ahead_kernel > 0,
            "seed {seed}: no volatile formula answered by a kernel"
        );
    }
    if alone && !legacy && !arm.one_thread && !arm.no_164 {
        let st = &wb.book().calc.stats;
        assert!(
            st.ahead_run_fused > 0,
            "seed {seed}: no run of values computed ahead stored as taken"
        );
    }
    let log = host.log.lock().unwrap().clone();
    (trace, log)
}

fn compare(seed: u64, mode: CalcMode) {
    compare_arms(seed, mode, (true, false), (false, true));
}

fn compare_arms(seed: u64, mode: CalcMode, old: (bool, bool), new: (bool, bool)) {
    let arm = |(legacy, fresh)| Arm {
        legacy,
        fresh,
        ..Arm::default()
    };
    compare_traces(seed, mode, arm(old), arm(new));
}

fn compare_traces(seed: u64, mode: CalcMode, old: Arm, new: Arm) {
    let (t_old, l_old) = script_arm(seed, mode, old);
    let (t_new, l_new) = script_arm(seed, mode, new);
    assert_eq!(l_old, l_new, "host calls, seed {seed} {mode:?}");
    assert_eq!(t_old.len(), t_new.len());
    for (i, (a, b)) in t_old.iter().zip(&t_new).enumerate() {
        if a != b {
            let at = a
                .bytes()
                .zip(b.bytes())
                .position(|(x, y)| x != y)
                .unwrap_or(0);
            let w = |s: &str| s[at.saturating_sub(60)..(at + 100).min(s.len())].to_string();
            panic!(
                "seed {seed} {mode:?}: trace entry {i} differs at byte {at}\nold: {}\nnew: {}",
                w(a),
                w(b)
            );
        }
    }
}

#[test]
fn volatile_scripts_automatic() {
    for seed in 0..6 {
        compare(seed, CalcMode::Automatic);
    }
}

#[test]
fn volatile_scripts_manual() {
    for seed in 10..16 {
        compare(seed, CalcMode::Manual);
    }
}

#[test]
fn volatile_scripts_fresh_marks() {
    for (seed, mode) in [
        (2, CalcMode::Automatic),
        (3, CalcMode::Automatic),
        (14, CalcMode::Manual),
    ] {
        compare_arms(seed, mode, (false, false), (false, true));
    }
}

#[test]
fn volatile_only_fresh_marks() {
    let run = |fresh: bool, threads: Option<usize>| {
        let mut wb = Workbook::new();
        wb.settings_edit(|e| e.options().no_fresh_marks = !fresh);
        if let Some(n) = threads {
            wb.settings_edit(|e| e.set_threads(n));
        }
        wb.seed_random(7);
        wb.set_fixed_now(Some(46000.25));
        wb.set_mode(CalcMode::Manual);
        let s = wb.model().sheet_at(0).id;
        let n = 3000;
        for r in 0..n {
            wb.set_value(CellAddr::new(s, r, 0), Value::Number(r as f64 * 0.25));
            let row = r + 1;
            for (c, f) in [
                format!("=A{row}*RAND()"),
                format!("=TODAY()+A{row}"),
                format!("=IF(NOW()>A{row},1,0)"),
            ]
            .iter()
            .enumerate()
            {
                wb.set_formula(CellAddr::new(s, r, 1 + c as u32), f)
                    .unwrap_or_else(|e| panic!("{f}: {e}"));
            }
        }
        let mut trace = Vec::new();
        for _ in 0..3 {
            let r = wb.full_recalc();
            trace.push(format!("n={} changed={:?}", r.evaluations, r.changed));
            trace.push(wb.debug_chain_keys());
            trace.push(dump(&wb, s, n));
        }
        let st = &wb.book().calc.stats;
        (trace, st.vol_fresh_skipped, st.fresh_filters_skipped)
    };
    for threads in [None, Some(1)] {
        let (old, ..) = run(false, threads);
        let (new, vol, filters) = run(true, threads);
        assert!(old == new, "{threads:?}: the traces differ");
        assert!(vol > 0, "{threads:?}: no volatile marking skipped");
        if threads.is_none() {
            assert!(filters > 0, "no dirty filter skipped");
        }
    }
}

#[test]
fn volatile_scripts_one_thread_marks() {
    for (seed, mode) in [
        (2, CalcMode::Automatic),
        (5, CalcMode::Automatic),
        (4, CalcMode::Automatic),
        (11, CalcMode::Manual),
        (14, CalcMode::Manual),
    ] {
        for one_thread in [true, false] {
            let arm = |no_128| Arm {
                fresh: true,
                one_thread,
                no_128,
                lists: true,
                ..Arm::default()
            };
            compare_traces(seed, mode, arm(true), arm(false));
        }
    }
}

#[test]
fn volatile_scripts_kernels() {
    for (seed, mode) in [(18, CalcMode::Automatic), (22, CalcMode::Manual)] {
        for one_thread in [false, true] {
            for kernel_mix in [true, false] {
                let arm = |no_kernel| Arm {
                    fresh: true,
                    one_thread,
                    no_kernel,
                    kernel_mix,
                    lists: true,
                    ..Arm::default()
                };
                compare_traces(seed, mode, arm(true), arm(false));
            }
        }
    }
}

#[test]
fn volatile_kernels_other_sheets_and_offset() {
    let run = |no_kernel: bool| {
        let mut wb = Workbook::new();
        wb.settings_edit(|e| e.options().no_vol_kernel = no_kernel);
        wb.seed_random(5);
        wb.set_fixed_now(Some(46000.75));
        wb.recalc();
        wb.set_mode(CalcMode::Manual);
        let s = wb.model().sheet_at(0).id;
        let s2 = wb.add_sheet("Sheet2").unwrap();
        let n = 3000u32;
        for r in 0..n {
            wb.set_value(CellAddr::new(s, r, 0), Value::Number((r % 17) as f64));
            wb.set_value(
                CellAddr::new(s2, r, 0),
                Value::Number((r % 13) as f64 * 0.5),
            );
        }
        let shapes = [
            "=Sheet2!A{r}*RAND()",
            "=OFFSET(A{r},0,0)+TODAY()",
            "=OFFSET(Sheet2!A{r},0,0)+RAND()",
            "=IF(OFFSET(A{r},0,0)>Sheet2!A{r},NOW(),1)",
        ];
        for r in 0..n {
            for (c, f) in shapes.iter().enumerate() {
                let f = f.replace("{r}", &(r + 1).to_string());
                wb.set_formula(CellAddr::new(s, r, 1 + c as u32), &f)
                    .unwrap();
            }
        }
        let before = wb.book().calc.stats.ahead_kernel;
        wb.full_recalc();
        let hits = wb.book().calc.stats.ahead_kernel - before;
        let rng = wb
            .book()
            .calc
            .state
            .rng
            .load(std::sync::atomic::Ordering::Relaxed);
        (dump(&wb, s, n), rng, hits)
    };
    let (v_old, rng_old, _) = run(true);
    let (v_new, rng_new, hits) = run(false);
    assert_eq!(rng_old, rng_new);
    assert!(v_old == v_new, "values differ");
    assert_eq!(hits, 4 * 3000, "every formula answered by its kernel");
}

#[test]
fn volatile_scripts_fused_run() {
    for (seed, mode) in [
        (2, CalcMode::Automatic),
        (5, CalcMode::Automatic),
        (3, CalcMode::Automatic),
        (11, CalcMode::Manual),
        (14, CalcMode::Manual),
    ] {
        for one_thread in [false, true] {
            for kernel_mix in [false, true] {
                let arm = |no_164| Arm {
                    fresh: true,
                    one_thread,
                    kernel_mix,
                    no_164,
                    lists: true,
                    stamps: true,
                    ..Arm::default()
                };
                compare_traces(seed, mode, arm(true), arm(false));
            }
        }
    }
}
