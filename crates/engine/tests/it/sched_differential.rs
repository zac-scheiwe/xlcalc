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
        cx: &mut CallContext<'_>,
    ) -> Result<Value, RuntimeError> {
        let _ = cx;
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

fn report(r: &RecalcReport) -> String {
    format!(
        "n={} changed={:?} circ={:?} sheets={:?}",
        r.evaluations, r.changed, r.circular, r.sheets
    )
}

fn dump(wb: &Workbook, sheet: SheetId, rows: u32, cols: u32) -> Vec<String> {
    let mut out = Vec::new();
    for r in 0..rows {
        for c in 0..cols {
            out.push(match wb.book().value(CellAddr::new(sheet, r, c)) {
                Value::Number(n) => format!("{:016x}", n.to_bits()),
                v => format!("{v:?}"),
            });
        }
    }
    out
}

struct Run {
    wb: Workbook,
    host: Arc<Host>,
    sheet: SheetId,
    trace: Vec<String>,
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Arm {
    Legacy,

    NoPlainRoot,

    NoForward,

    New,
}

impl Run {
    fn new(arm: Arm, mode: CalcMode, threads: usize) -> Run {
        let mut wb = Workbook::new();
        wb.settings_edit(|e| e.options().legacy_sched = arm == Arm::Legacy);
        wb.settings_edit(|e| e.options().no_plain_root = arm == Arm::NoPlainRoot);
        wb.settings_edit(|e| e.options().no_forward = arm == Arm::NoForward);
        wb.settings_edit(|e| e.set_threads(threads));

        wb.settings_edit(|e| e.options().no_mtr = true);
        wb.seed_random(7);
        let host = Arc::new(Host::default());
        wb.set_function_host(Some(host.clone()));
        wb.set_mode(mode);
        let sheet = wb.model().sheet_at(0).id;
        Run {
            wb,
            host,
            sheet,
            trace: Vec::new(),
        }
    }

    fn note(&mut self, what: &str, r: &RecalcReport, rows: u32, cols: u32) {
        self.trace.push(format!("{what}: {}", report(r)));
        self.trace.push(self.wb.debug_chain_keys());
        let sheet = self.sheet;
        self.trace.extend(dump(&self.wb, sheet, rows, cols));
    }
}

const COLS: u32 = 4;

fn a1(g: &mut Rng, rows: u32) -> String {
    format!(
        "{}{}",
        (b'A' + g.next(COLS) as u8) as char,
        g.next(rows) + 1
    )
}

fn formula(g: &mut Rng, rows: u32) -> String {
    match g.next(30) {
        24 => format!("={}^2-{}*0.5", a1(g, rows), a1(g, rows)),
        25 => format!("=({}-{})/3", a1(g, rows), a1(g, rows)),
        26 => format!("=-{}+$B$2", a1(g, rows)),
        27 => "=1/3+2".into(),
        28 => format!("={}%+1", a1(g, rows)),
        0..=5 => format!("={}+1", a1(g, rows)),
        6 | 7 => format!("={}+{}", a1(g, rows), a1(g, rows)),
        8 => format!("={}*2-{}", a1(g, rows), a1(g, rows)),
        9 | 10 => format!("=IF({}>5,{},{})", a1(g, rows), a1(g, rows), a1(g, rows)),
        11 => format!("=SUM({}:{})", a1(g, rows), a1(g, rows)),
        12 => format!("=DOUBLEIT({})", a1(g, rows)),
        13 => "=RAND()".into(),
        14 => format!("={}+RAND()", a1(g, rows)),
        15 => format!("=ABS({})", a1(g, rows)),
        16 => format!("=MAX({},{},3)", a1(g, rows), a1(g, rows)),
        17 => format!("=\"x\"&{}", a1(g, rows)),
        18 => format!("=IF({}>1,1,{})", a1(g, rows), a1(g, rows)),
        19 => format!("=INDIRECT(\"{}\")+1", a1(g, rows)),
        20 => format!("={}", a1(g, rows)),
        21 => format!("=-{}", a1(g, rows)),
        22 => format!("={}/{}", a1(g, rows), a1(g, rows)),
        _ => format!("={}+1", a1(g, rows)),
    }
}

fn script(seed: u64, arm: Arm, walk: bool) -> (Vec<String>, Vec<String>) {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0x5ced);
    let mode = if seed.is_multiple_of(3) {
        CalcMode::Manual
    } else {
        CalcMode::Automatic
    };
    let mut run = Run::new(arm, mode, if seed.is_multiple_of(5) { 1 } else { 0 });
    if walk || seed % 7 == 3 {
        run.wb.settings_edit(|e| e.set_multi_threaded(false));
    }
    let rows = 6 + g.next(20);
    let s = run.sheet;
    for _ in 0..10 + g.next(60) {
        let at = CellAddr::new(s, g.next(rows), g.next(COLS));
        let text = match g.next(7) {
            0 => format!("{}", g.next(9)),
            1 => ["x", "#N/A", "TRUE", ""][g.next(4) as usize].to_string(),
            _ => formula(&mut g, rows),
        };
        let r = run.wb.set_input(at, &text).unwrap_or_default();
        run.note(&format!("enter {at:?} {text}"), &r, rows + 2, COLS);
    }
    for _ in 0..20 {
        let at = CellAddr::new(s, g.next(rows), g.next(COLS));
        let r = match g.next(8) {
            0..=2 => run.wb.set_value(at, Value::Number(g.next(12) as f64 * 0.5)),
            3 | 4 => {
                let text = formula(&mut g, rows);
                run.wb.set_input(at, &text).unwrap_or_default()
            }
            5 => run.wb.clear(at),
            6 => run.wb.full_recalc(),
            _ => {
                let r0 = g.next(rows);
                let _ = run.wb.insert_rows(s, r0, 1);
                run.wb.recalc()
            }
        };
        run.note(&format!("edit {at:?}"), &r, rows + 2, COLS);
    }
    let r = run.wb.full_recalc();
    run.note("final", &r, rows + 2, COLS);
    let log = run.host.log.lock().unwrap().clone();
    (run.trace, log)
}

#[test]
fn random_scripts_schedule_the_same() {
    for seed in 0..400 {
        let (t_old, l_old) = script(seed, Arm::Legacy, false);
        let (t_new, l_new) = script(seed, Arm::New, false);
        assert_eq!(l_old, l_new, "host calls differ, seed {seed}");
        if let Some(i) = (0..t_old.len().max(t_new.len())).find(|&i| t_old.get(i) != t_new.get(i)) {
            panic!(
                "seed {seed}: step {i} differs\nold: {:?}\nnew: {:?}",
                t_old.get(i),
                t_new.get(i)
            );
        }
    }
}

#[test]
fn random_scripts_walk_the_same() {
    for seed in 0..600 {
        let (t_old, l_old) = script(seed, Arm::Legacy, true);
        let (t_new, l_new) = script(seed, Arm::New, true);
        assert_eq!(l_old, l_new, "host calls differ, seed {seed}");
        if let Some(i) = (0..t_old.len().max(t_new.len())).find(|&i| t_old.get(i) != t_new.get(i)) {
            panic!(
                "seed {seed}: step {i} differs
old: {:?}
new: {:?}",
                t_old.get(i),
                t_new.get(i)
            );
        }
    }
}

fn big(arm: Arm, threads: usize, mode: CalcMode) -> (Vec<String>, Vec<String>, (u64, u64)) {
    let mut run = Run::new(arm, CalcMode::Manual, threads);
    let s = run.sheet;
    let n = 6000u32;
    run.wb.set_value(CellAddr::new(s, 0, 0), Value::Number(1.0));
    for r in 1..n {
        let f = match r % 500 {
            7 => format!("=IF(A{r}>1e9,B{r},A{r}+1)"),
            9 => format!("=A{r}+RAND()*0"),
            11 => format!("=DOUBLEIT(A{r})"),
            13..=40 => format!("=A{r}*1.0001+$C$2"),
            41 => format!("=-(A{r}^2)/(A{r}+$C$3)"),

            42..=60 => format!("=C{r}*1.5-$C$2"),
            _ => format!("=A{r}+1"),
        };
        run.wb.set_formula(CellAddr::new(s, r, 0), &f).unwrap();
        run.wb
            .set_formula(CellAddr::new(s, r, 1), &format!("=C{}*2", r + 1))
            .unwrap();
        run.wb
            .set_value(CellAddr::new(s, r, 2), Value::Number(r as f64));
    }
    let mut g = Rng(99);
    let mut trace = Vec::new();
    let mut snap = |run: &Run, what: &str, r: &RecalcReport| {
        trace.push(format!("{what}: {}", report(r)));
        trace.push(run.wb.debug_chain_keys());
        let v: Vec<String> = [0u32, 1, 6, 8, 10, 500, 3000, n - 1]
            .iter()
            .map(|&r| {
                format!(
                    "{:?}/{:?}",
                    run.wb.book().value(CellAddr::new(s, r, 0)),
                    run.wb.book().value(CellAddr::new(s, r, 1))
                )
            })
            .collect();
        trace.push(v.join(" "));
    };
    run.wb.set_mode(mode);
    let r = run.wb.full_recalc();
    snap(&run, "full", &r);
    for k in 0..6 {
        let row = g.next(n);
        let r = if k % 2 == 0 {
            run.wb
                .set_value(CellAddr::new(s, row, 0), Value::Number(k as f64 + 0.25))
        } else {
            run.wb
                .set_value(CellAddr::new(s, row, 2), Value::Number(k as f64 * 3.0))
        };
        snap(&run, "edit", &r);
        let r = run.wb.recalc();
        snap(&run, "recalc", &r);
    }
    let r = run
        .wb
        .insert_rows(s, 100, 2)
        .map(|_| run.wb.recalc())
        .unwrap_or_default();
    snap(&run, "insert", &r);
    let log = run.host.log.lock().unwrap().clone();
    let stats = &run.wb.book().calc.stats;
    (trace, log, (stats.plain_roots, stats.forwarded))
}

#[test]
fn long_chains_schedule_the_same() {
    for (threads, mode) in [
        (0, CalcMode::Automatic),
        (1, CalcMode::Automatic),
        (0, CalcMode::Manual),
    ] {
        let (t_old, l_old, _) = big(Arm::Legacy, threads, mode);
        let (t_new, l_new, _) = big(Arm::New, threads, mode);
        assert_eq!(l_old, l_new, "host calls differ ({threads}, {mode:?})");
        assert_eq!(t_old, t_new, "trace differs ({threads}, {mode:?})");
    }
}

#[test]
fn random_scripts_plain_root_the_same() {
    for seed in 0..400 {
        let (t_off, l_off) = script(seed, Arm::NoPlainRoot, false);
        let (t_on, l_on) = script(seed, Arm::New, false);
        assert_eq!(l_off, l_on, "host calls differ, seed {seed}");
        if let Some(i) = (0..t_off.len().max(t_on.len())).find(|&i| t_off.get(i) != t_on.get(i)) {
            panic!(
                "seed {seed}: step {i} differs
off: {:?}
on: {:?}",
                t_off.get(i),
                t_on.get(i)
            );
        }
    }
}

#[test]
fn long_chains_plain_root_the_same() {
    for (threads, mode) in [
        (0, CalcMode::Automatic),
        (1, CalcMode::Automatic),
        (0, CalcMode::Manual),
    ] {
        let (t_off, l_off, n_off) = big(Arm::NoPlainRoot, threads, mode);
        let (t_on, l_on, n_on) = big(Arm::New, threads, mode);
        assert_eq!(n_off.0, 0);
        assert!(n_on.0 > 0, "no root completed inline ({threads}, {mode:?})");
        assert_eq!(l_off, l_on, "host calls differ ({threads}, {mode:?})");
        assert_eq!(t_off, t_on, "trace differs ({threads}, {mode:?})");
    }
}

#[test]
fn random_scripts_forward_the_same() {
    for seed in 0..400 {
        let (t_off, l_off) = script(seed, Arm::NoForward, false);
        let (t_on, l_on) = script(seed, Arm::New, false);
        assert_eq!(l_off, l_on, "host calls differ, seed {seed}");
        if let Some(i) = (0..t_off.len().max(t_on.len())).find(|&i| t_off.get(i) != t_on.get(i)) {
            panic!(
                "seed {seed}: step {i} differs
off: {:?}
on: {:?}",
                t_off.get(i),
                t_on.get(i)
            );
        }
    }
}

#[test]
fn long_chains_forward_the_same() {
    for (threads, mode) in [
        (0, CalcMode::Automatic),
        (1, CalcMode::Automatic),
        (0, CalcMode::Manual),
    ] {
        let (t_off, l_off, n_off) = big(Arm::NoForward, threads, mode);
        let (t_on, l_on, n_on) = big(Arm::New, threads, mode);
        assert_eq!(n_off.1, 0);
        assert!(n_on.1 > 0, "no root forwarded ({threads}, {mode:?})");
        assert_eq!(l_off, l_on, "host calls differ ({threads}, {mode:?})");
        assert_eq!(t_off, t_on, "trace differs ({threads}, {mode:?})");
    }
}
