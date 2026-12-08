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
        matches!(name, "COUNTIT").then(|| Signature {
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
        let a = match args.first() {
            Some(Arg::Value(Value::Number(n))) => *n,
            _ => -1.0,
        };
        let mut log = self.log.lock().unwrap();
        log.push(format!("{name} {a}"));

        Ok(Value::Number(a + log.len() as f64 * 1e-6))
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

const COLS: u32 = 7;

fn dump(wb: &Workbook, s: SheetId, rows: u32, out: &mut String) {
    for r in 0..rows {
        for c in 0..COLS {
            match wb.book().value(CellAddr::new(s, r, c)) {
                Value::Number(n) => out.push_str(&format!("{:016x} ", n.to_bits())),
                v => out.push_str(&format!("{v:?} ")),
            }
        }
        out.push('\n');
    }
}

fn formula(g: &mut Rng, kind: u32, r: u32, n: u32) -> String {
    let row = r + 1;
    let other = g.next(n) + 1;
    let col = ["B", "C", "D", "E", "F", "G"][g.next(6) as usize];
    match kind {
        0 => format!("=A{row}*RAND()"),
        1 => format!("=TODAY()+A{row}"),
        2 => format!("=IF(NOW()>A{row},1,0)"),
        3 => format!("=A{row}+RAND()*2+RAND()"),
        4 => format!("=OFFSET(A{row},{},0)", g.next(5) as i32 - 2),
        5 => format!("=OFFSET(A{row},0,{})+1", 1 + g.next(COLS - 1)),
        6 => format!("=IF(A{row}>3,RAND(),{col}{other})"),
        7 => format!("={col}{other}*RAND()"),
        8 => format!("=Sheet2!A{row}*RAND()+NOW()-NOW()"),
        9 => format!("=OFFSET(Sheet2!B{row},0,0)*2"),
        10 => format!("=OFFSET({col}{other},0,0)+RAND()"),
        11 => format!("=ROUND(A{row}*RAND(),2)+MOD(A{row},3)"),

        20 => "=TODAY()".into(),
        21 => format!("=RAND()*{}", 1 + g.next(20)),
        22 => format!("=NOW()-{}+RAND()", g.next(3)),

        12 => format!("=RANDBETWEEN(1,{})+A{row}", 2 + g.next(50)),
        13 => "=RAND()".into(),
        14 => format!("=INDIRECT(\"{col}{other}\")+1"),
        15 => format!("=COUNTIT(A{row})+RAND()"),
        16 => format!("=COUNTIT({col}{other})"),

        17 => format!("={col}{other}+1"),
        18 => format!("=A{row}*2+{col}{row}"),
        _ => format!("=A{row}+1"),
    }
}

fn script(
    seed: u64,
    reference: bool,
    threads: usize,
    mode: CalcMode,
) -> (Vec<String>, Vec<String>, u64) {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0x1111);
    let mut wb = Workbook::new();
    wb.settings_edit(|e| {
        e.options().no_seq_volatile = reference;
        e.set_threads(threads);
    });
    wb.seed_random(seed + 7);

    wb.set_fixed_now(Some(46000.123456789 + seed as f64));

    wb.recalc();
    let host = Arc::new(Host::default());
    wb.set_function_host(Some(host.clone()));
    wb.set_mode(CalcMode::Manual);
    let s = wb.model().sheet_at(0).id;
    wb.add_sheet("Sheet2").unwrap();
    let s2 = wb.model().sheet_at(1).id;
    let n = 400 + g.next(300);

    let kinds = if seed.is_multiple_of(3) { 15 } else { 23 };
    let pick = |g: &mut Rng| {
        let k = g.next(kinds);
        if kinds == 15 && k >= 12 {
            20 + (k - 12)
        } else {
            k
        }
    };
    for r in 0..n {
        let v = Value::Number(g.next(12) as f64 * 0.5);
        wb.set_value(CellAddr::new(s, r, 0), v.clone());
        wb.set_value(CellAddr::new(s2, r, 0), v);
        let f = format!("=A{}*3+RAND()", r + 1);
        wb.set_formula(CellAddr::new(s2, r, 1), &f).unwrap();
    }
    for c in 1..COLS {
        for r in 0..n {
            let k = pick(&mut g);
            let f = formula(&mut g, k, r, n);
            wb.set_formula(CellAddr::new(s, r, c), &f)
                .unwrap_or_else(|e| panic!("{f}: {e}"));
        }
    }
    let note = |wb: &Workbook, trace: &mut Vec<String>, what: &str, r: &RecalcReport| {
        trace.push(format!(
            "{what}: n={} changed={:?} circ={:?} sheets={:?} rng={:x}",
            r.evaluations,
            r.changed,
            r.circular,
            r.sheets,
            wb.book()
                .calc
                .state
                .rng
                .load(std::sync::atomic::Ordering::Relaxed)
        ));
        trace.push(wb.debug_chain_keys());
        let mut d = String::new();
        dump(wb, s, n, &mut d);
        dump(wb, s2, n, &mut d);
        trace.push(d);
    };
    let mut trace = Vec::new();
    wb.set_mode(mode);
    let r = wb.full_recalc();
    note(&wb, &mut trace, "full", &r);
    for step in 0..8 {
        let r = match step % 4 {
            0 => wb.set_value(
                CellAddr::new(s, g.next(n), 0),
                Value::Number(g.next(40) as f64),
            ),
            1 => {
                let (r, c) = (g.next(n), 1 + g.next(COLS - 1));
                let k = pick(&mut g);
                let f = formula(&mut g, k, r, n);
                wb.set_input(CellAddr::new(s, r, c), &f).unwrap_or_default()
            }
            2 => wb.set_value(
                CellAddr::new(s2, g.next(n), 0),
                Value::Number(g.next(40) as f64),
            ),
            _ => wb.full_recalc(),
        };
        note(&wb, &mut trace, &format!("step {step}"), &r);
        if mode == CalcMode::Manual {
            let r = wb.recalc();
            note(&wb, &mut trace, &format!("recalc {step}"), &r);
        }
    }
    let log = host.log.lock().unwrap().clone();
    (trace, log, wb.book().calc.stats.seq_volatile)
}

fn compare(seed: u64, threads: usize, mode: CalcMode) {
    let (t_old, l_old, _) = script(seed, true, threads, mode);
    let (t_new, l_new, hits) = script(seed, false, threads, mode);
    if threads == 1 {
        assert!(hits > 0, "seed {seed}: the lane never ran");
    }
    assert_eq!(l_old, l_new, "host calls, seed {seed} {threads}T {mode:?}");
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
                "seed {seed} {threads}T {mode:?}: trace entry {i} differs at byte {at}\nold: {}\nnew: {}",
                w(a),
                w(b)
            );
        }
    }
}

#[test]
fn seq_volatile_one_thread_automatic() {
    for seed in 0..5 {
        compare(seed, 1, CalcMode::Automatic);
    }
}

#[test]
fn seq_volatile_one_thread_manual() {
    for seed in 10..15 {
        compare(seed, 1, CalcMode::Manual);
    }
}

#[test]
fn seq_volatile_all_threads_automatic() {
    for seed in 20..24 {
        compare(seed, 0, CalcMode::Automatic);
    }
}

#[test]
fn seq_volatile_all_threads_manual() {
    for seed in 30..34 {
        compare(seed, 0, CalcMode::Manual);
    }
}

#[test]
fn seq_volatile_without_reference() {
    let run = |reference: bool| {
        let mut wb = Workbook::new();
        wb.settings_edit(|e| {
            e.options().no_seq_volatile = reference;
            e.set_threads(1);
        });
        wb.seed_random(99);
        wb.set_fixed_now(Some(46000.5));
        wb.recalc();
        let s = wb.model().sheet_at(0).id;
        let shapes = [
            "=TODAY()",
            "=RAND()*10",
            "=NOW()-1",
            "=RAND()",
            "=NOW()-2+RAND()",
        ];
        for (r, f) in shapes.iter().enumerate() {
            wb.set_formula(CellAddr::new(s, r as u32, 0), f).unwrap();
        }
        let before = wb.book().calc.stats.seq_volatile;
        wb.full_recalc();
        let mut out = String::new();
        dump(&wb, s, shapes.len() as u32, &mut out);
        let rng = wb
            .book()
            .calc
            .state
            .rng
            .load(std::sync::atomic::Ordering::Relaxed);
        (out, rng, wb.book().calc.stats.seq_volatile - before)
    };
    let (v_old, rng_old, _) = run(true);
    let (v_new, rng_new, hits) = run(false);
    assert_eq!(v_old, v_new);
    assert_eq!(rng_old, rng_new);
    assert_eq!(hits, 5, "every shape takes the lane");
}
