use std::sync::{Arc, Mutex};

use xlcalc::Workbook;
use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::{CalcMode, RecalcReport};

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

fn dump(wb: &Workbook, s: SheetId, rows: u32, cols: u32) -> String {
    let mut out = String::new();
    for r in 0..rows {
        for c in 0..cols {
            match wb.book().value(CellAddr::new(s, r, c)) {
                Value::Number(n) => out.push_str(&format!("{:016x} ", n.to_bits())),
                v => out.push_str(&format!("{v:?} ")),
            }
        }
        out.push('\n');
    }
    out
}

fn script(seed: u64, one_by_one: bool, mode: CalcMode) -> (Vec<String>, Vec<String>, u64) {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0xfa40);
    let kind = seed % 5;
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.options().no_bulk_mark = one_by_one);
    wb.seed_random(seed + 1);
    let host = Arc::new(Host::default());
    wb.set_function_host(Some(host.clone()));
    wb.set_mode(CalcMode::Manual);
    let s = wb.model().sheet_at(0).id;
    let d = wb.add_sheet("Data").unwrap();
    let n = 2300 + g.next(700);
    for r in 0..n {
        wb.set_value(CellAddr::new(d, r, 0), Value::Number(g.next(50) as f64));
    }

    let mut rows: Vec<u32> = (0..n).collect();
    for i in (1..rows.len()).rev() {
        rows.swap(i, g.next(i as u32 + 1) as usize);
    }
    for &r in &rows {
        let row = r + 1;
        let f = match (kind, g.next(400)) {
            (2, 0) => "=SEQUENCE(1,2)+Data!$A$1".to_string(),
            (3, 0..=9) => format!("=Data!$A$1*RAND()+Data!A{row}"),
            (3, 10..=14) => format!("=DOUBLEIT(Data!$A$1)+Data!A{row}"),
            (3, 15..=19) => format!("=Data!$A$1+OFFSET(Data!A1,{r},0)"),
            _ => format!("=Data!$A$1+Data!A{row}"),
        };
        let c = if f.starts_with("=SEQUENCE") { 2 } else { 0 };
        wb.set_formula(CellAddr::new(s, r, c), &f)
            .unwrap_or_else(|e| panic!("{f}: {e}"));
    }
    if kind == 1 {
        for _ in 0..20 {
            let (r, k) = (g.next(n), g.next(n) + 1);
            wb.set_formula(CellAddr::new(s, r, 1), &format!("=A{k}*2"))
                .unwrap();
        }
    }
    let mut trace = Vec::new();
    let note = |wb: &Workbook, trace: &mut Vec<String>, what: &str, r: &RecalcReport| {
        let st = &wb.book().calc.state;
        trace.push(format!(
            "{what}: n={} changed={:?} circ={:?} sheets={:?} dirty={:?} entered={:?}",
            r.evaluations, r.changed, r.circular, r.sheets, st.dirty_list, st.entered
        ));
        trace.push(wb.debug_chain_keys());
        trace.push(dump(wb, s, n, 4));
    };
    wb.set_mode(mode);
    let r = wb.full_recalc();
    note(&wb, &mut trace, "full", &r);
    for step in 0..6 {
        if kind == 4 && mode == CalcMode::Manual && step % 2 == 0 {
            for _ in 0..5 {
                let r = wb.set_value(
                    CellAddr::new(d, 1 + g.next(n - 1), 0),
                    Value::Number(g.next(40) as f64),
                );
                note(&wb, &mut trace, &format!("pre {step}"), &r);
            }
        }
        let r = wb.set_value(CellAddr::new(d, 0, 0), Value::Number(g.next(40) as f64));
        note(&wb, &mut trace, &format!("step {step}"), &r);
        if mode == CalcMode::Manual && step % 3 != 1 {
            let r = wb.recalc();
            note(&wb, &mut trace, &format!("recalc {step}"), &r);
        }
    }
    let together = wb.book().calc.stats.deps_marked_together;
    let log = host.log.lock().unwrap().clone();
    (trace, log, together)
}

fn compare(seed: u64, mode: CalcMode) {
    let (t_old, l_old, together_old) = script(seed, true, mode);
    let (t_new, l_new, together) = script(seed, false, mode);
    assert_eq!(
        together_old, 0,
        "seed {seed}: the reference arm marked together"
    );
    if matches!(seed % 5, 0 | 4) {
        assert!(
            together > 0,
            "seed {seed} {mode:?}: the bulk mark did not run"
        );
    }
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
fn fanout_marks_the_same_automatic() {
    for seed in 0..5 {
        compare(seed, CalcMode::Automatic);
    }
}

#[test]
fn fanout_marks_the_same_manual() {
    for seed in 10..15 {
        compare(seed, CalcMode::Manual);
    }
}
