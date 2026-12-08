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
        let param = match name {
            "COUNTIT" => ParamKind::Value,
            "REFSUM" => ParamKind::Reference,
            _ => return None,
        };
        Some(Signature {
            params: vec![param],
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
        let mut log = self.log.lock().unwrap();
        let a = match args.first() {
            Some(Arg::Ref(areas)) => {
                let mut seen = Vec::new();
                let mut sum = 0.0;
                for a in areas {
                    for r in a.rect.r0..=a.rect.r1 {
                        for c in a.rect.c0..=a.rect.c1 {
                            let v = cx.view().value(CellAddr::new(a.sheet, r, c));
                            if let Value::Number(n) = v {
                                sum += n;
                            }
                            seen.push(format!("{v:?}"));
                        }
                    }
                }
                log.push(format!("{name} {}", seen.join(",")));
                sum
            }
            Some(Arg::Value(Value::Number(n))) => {
                log.push(format!("{name} {n}"));
                *n
            }
            a => {
                log.push(format!("{name} {a:?}"));
                -1.0
            }
        };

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
    let up = r.max(1);
    let other = g.next(n) + 1;
    let col = ["B", "C", "D", "E", "F", "G"][g.next(6) as usize];
    match kind {
        0 => format!("=A{row}*1.5+{col}{other}"),
        1 => format!("={col}{up}+1"),
        2 => format!("=IF(A{row}>3,A{row}*2,{col}{other})"),
        3 => format!("=IF({col}{other}>2,{col}{up},A{row}/3)"),
        4 => format!("=TEXT({col}{other},\"0.00\")&\"x\""),
        5 => format!("=ROUND({col}{other}*1.01,2)+MAX(A{row},{col}{up})"),
        6 => format!("=SUM({col}{}:{col}{})", up, (up + 3).min(n)),
        7 => format!("=Sheet2!B{row}+{col}{other}"),

        8 => format!("=A{row}*RAND()"),
        9 => format!("=OFFSET(A{row},0,{})+1", 1 + g.next(COLS - 1)),
        10 => format!("=RANDBETWEEN(1,9)+{col}{other}"),

        11 => format!("=COUNTIT({col}{other})"),
        12 => format!("=REFSUM({col}{other})+A{row}"),
        13 => format!("=COUNTIT(A{row})+{col}{up}"),
        14 => format!("=INDIRECT(\"{col}{other}\")+1"),
        15 => format!("=REFSUM({col}{up}:{col}{})", (up + 2).min(n)),

        _ => format!("={col}{other}*2+A{row}"),
    }
}

fn script(
    seed: u64,
    reference: bool,
    threads: usize,
    mode: CalcMode,
) -> (Vec<String>, Vec<String>) {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0x2222);
    let mut wb = Workbook::new();
    wb.settings_edit(|e| {
        e.options().no_mtr_lanes = reference;
        e.set_threads(threads);
        e.set_multi_threaded(true);
    });
    wb.seed_random(seed + 3);
    wb.set_fixed_now(Some(46000.25 + seed as f64));
    wb.recalc();
    let host = Arc::new(Host::default());
    wb.set_function_host(Some(host.clone()));
    wb.set_mode(CalcMode::Manual);
    let s = wb.model().sheet_at(0).id;
    wb.add_sheet("Sheet2").unwrap();
    let s2 = wb.model().sheet_at(1).id;

    let n = if threads == 1 { 150 } else { 450 } + g.next(150);

    let pick = |g: &mut Rng| {
        if g.next(3) == 0 {
            8 + g.next(9)
        } else {
            g.next(8)
        }
    };
    for r in 0..n {
        let v = Value::Number(g.next(12) as f64 * 0.5);
        wb.set_value(CellAddr::new(s, r, 0), v.clone());
        wb.set_value(CellAddr::new(s2, r, 0), v);
        let f = format!("=A{}*3+1", r + 1);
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
    let stats = &wb.book().calc.stats;
    assert!(stats.mtr_passes > 0, "seed {seed}: the MTR task never ran");
    if !reference {
        assert!(
            stats.fast_hits + stats.plain_roots > 0,
            "seed {seed}: no lane ran"
        );
    }
    let log = host.log.lock().unwrap().clone();
    (trace, log)
}

fn compare(seed: u64, threads: usize, mode: CalcMode) {
    let (t_old, l_old) = script(seed, true, threads, mode);
    let (t_new, l_new) = script(seed, false, threads, mode);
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
fn mtr_lanes_one_thread_automatic() {
    for seed in 0..5 {
        compare(seed, 1, CalcMode::Automatic);
    }
}

#[test]
fn mtr_lanes_one_thread_manual() {
    for seed in 10..14 {
        compare(seed, 1, CalcMode::Manual);
    }
}

#[test]
fn mtr_lanes_all_threads_automatic() {
    for seed in 20..25 {
        compare(seed, 0, CalcMode::Automatic);
    }
}

#[test]
fn mtr_lanes_all_threads_manual() {
    for seed in 30..34 {
        compare(seed, 0, CalcMode::Manual);
    }
}
