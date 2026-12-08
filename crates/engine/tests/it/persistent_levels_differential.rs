use std::sync::{Arc, Mutex};

use xlcalc::Workbook;
use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
use xlcalc_core::address::CellAddr;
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

fn dump(wb: &Workbook, label: &str, r: &RecalcReport, out: &mut Vec<String>) {
    out.push(format!(
        "{label}: evals={} changed={:?} circ={:?} sheets={:?} stores={}",
        r.evaluations,
        r.changed,
        r.circular,
        r.sheets,
        wb.book().calc.state.stores
    ));
    for (i, sh) in wb.model().sheets().enumerate() {
        let id = sh.id;
        let Some(rc) = wb.model().used_range(id) else {
            continue;
        };
        for row in rc.r0..=rc.r1 {
            for col in rc.c0..=rc.c1 {
                let at = CellAddr::new(id, row, col);
                let v = match wb.book().value(at) {
                    Value::Number(n) => format!("n{:x}", n.to_bits()),
                    v => format!("{v:?}"),
                };
                let stored = wb.book().model.formula_at(at).map(|g| {
                    let f = wb.book().model.formula(g);
                    let fh = wb.book().model.hot(g);
                    (f.stored, fh.dirty, fh.seq)
                });
                out.push(format!("{label}/{i}!{row},{col}={v} {stored:?}"));
            }
        }
    }
}

const W: u32 = 300;
const K: u32 = 30;

const W2: u32 = 3000;
const K2: u32 = 4;

const CTL: u32 = 40;

fn col(c: u32) -> String {
    let mut c = c + 1;
    let mut s = Vec::new();
    while c > 0 {
        let m = (c - 1) % 26;
        s.push(b'A' + m as u8);
        c = (c - m - 1) / 26;
    }
    s.reverse();
    String::from_utf8(s).unwrap()
}

struct Run {
    out: Vec<String>,
    host: Vec<String>,
    runs: u64,
}

fn run(persistent: bool) -> Run {
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.options().no_persistent_levels = !persistent);
    wb.settings_edit(|e| e.set_threads(0));
    let host = Arc::new(Host::default());

    wb.settings_edit(|e| e.options().no_mtr = true);
    wb.set_function_host(Some(host.clone()));
    wb.add_sheet("Wide").unwrap();
    let s = wb.model().sheet_at(0).id;
    let s2 = wb.model().sheet_at(1).id;
    let set_on = |wb: &mut Workbook, sh, r: u32, c: u32, f: &str| {
        wb.set_input(CellAddr::new(sh, r, c), f)
            .unwrap_or_else(|e| panic!("{r},{c} := {f}: {e}"))
    };
    let set = |wb: &mut Workbook, r: u32, c: u32, f: &str| set_on(wb, s, r, c, f);
    let ctl = col(CTL);
    let mut out = Vec::new();
    wb.set_mode(CalcMode::Manual);

    set(&mut wb, 0, CTL, "1e9");
    set(&mut wb, 1, CTL, "1");
    set(&mut wb, 2, CTL, "0");
    set(&mut wb, 3, CTL, "5");

    let (c10, c12, c20) = (col(10), col(12), col(20));

    set(
        &mut wb,
        W + 5,
        11,
        &format!("=IF({c10}1>{ctl}1,DOUBLEIT({c10}1),0)"),
    );

    set(
        &mut wb,
        W + 5,
        13,
        &format!("=IF({ctl}2=1,{c12}1,{c12}1:{c12}2)"),
    );

    set(&mut wb, W + 5, 21, &format!("={c20}2+1"));
    for r in 0..W {
        set(&mut wb, r, 0, &format!("{}", r as f64 * 0.37 + 1.0));
    }
    for c in 1..=K {
        let p = col(c - 1);

        let rows = if c == 15 { 10 } else { W };
        for r in 0..rows {
            let n = r + 1;
            let f = match c % 3 {
                0 => format!("={p}{n}*1.0001+A{n}"),
                1 => format!("=IF(MOD(ROW()+{c},7)=0,1/0,IFERROR({p}{n},2)+1)"),
                _ => format!("=LEN(IFERROR({p}{n},0)&\"t\")+IFERROR({p}{n},1)"),
            };
            set(&mut wb, r, c, &f);
        }
    }
    for r in 0..W2 {
        set_on(&mut wb, s2, r, 0, &format!("{}", r as f64 * 0.11 + 2.0));
    }
    for c in 1..=K2 {
        let p = col(c - 1);
        for r in 0..W2 {
            let n = r + 1;
            let f = match c % 2 {
                0 => format!("=TEXT({p}{n},\"0.0\")&\"w\""),
                _ => format!("=IFERROR(VALUE(LEFT({p}{n},4)),{p}{n})*1.5+A{n}"),
            };
            set_on(&mut wb, s2, r, c, &f);
        }
    }
    wb.set_mode(CalcMode::Automatic);
    let full = |wb: &mut Workbook, label: &str, out: &mut Vec<String>| {
        let r = wb.full_recalc();
        dump(wb, label, &r, out);
    };
    full(&mut wb, "full1", &mut out);
    full(&mut wb, "full2", &mut out);
    full(&mut wb, "full3", &mut out);
    let r = set(&mut wb, 10, 0, "99");
    dump(&wb, "edit", &r, &mut out);
    full(&mut wb, "full_edit", &mut out);
    let r = set(&mut wb, 20, 0, "-5");
    dump(&wb, "edit_neg", &r, &mut out);
    full(&mut wb, "full_edit_neg", &mut out);

    let r = set(&mut wb, 0, CTL, "0");
    dump(&wb, "unstored", &r, &mut out);
    full(&mut wb, "full_unstored", &mut out);
    full(&mut wb, "full_unstored2", &mut out);
    let r = set(&mut wb, 0, CTL, "1e9");
    dump(&wb, "unstored_back", &r, &mut out);
    full(&mut wb, "full_unstored_back", &mut out);

    set(&mut wb, 2, CTL, "1");
    let range = format!("=IF({ctl}3=1,SUM(B1:INDEX(B1:B{W},{ctl}4)),{c20}2)");
    let r = set(&mut wb, W + 5, 21, &range);
    dump(&wb, "deferred", &r, &mut out);
    full(&mut wb, "full_deferred", &mut out);
    full(&mut wb, "full_deferred2", &mut out);
    let r = set(&mut wb, W + 5, 21, &format!("={c20}2+1"));
    dump(&wb, "deferred_back", &r, &mut out);
    full(&mut wb, "full_deferred_back", &mut out);
    full(&mut wb, "full_deferred_back2", &mut out);

    wb.set_mode(CalcMode::Manual);
    set(&mut wb, 1, CTL, "2");
    full(&mut wb, "full_array_manual", &mut out);
    wb.set_mode(CalcMode::Automatic);
    full(&mut wb, "full_array", &mut out);
    let r = set(&mut wb, 1, CTL, "1");
    dump(&wb, "array_back", &r, &mut out);
    full(&mut wb, "full_array_back", &mut out);
    full(&mut wb, "full_array_back2", &mut out);

    set(&mut wb, W + 6, 13, "4");
    let r = set(&mut wb, 1, CTL, "2");
    dump(&wb, "blocked", &r, &mut out);
    full(&mut wb, "full_blocked", &mut out);
    full(&mut wb, "full_blocked2", &mut out);
    let r = set(&mut wb, 1, CTL, "1");
    dump(&wb, "blocked_back", &r, &mut out);
    full(&mut wb, "full_blocked_back", &mut out);
    full(&mut wb, "full_blocked_back2", &mut out);

    set(&mut wb, 0, CTL + 2, &format!("={}2/2+1", col(CTL + 2)));
    set(&mut wb, 1, CTL + 2, &format!("={}1/2+1", col(CTL + 2)));
    let r = wb.set_iteration(true, Some(50), Some(0.0001));
    dump(&wb, "iteration", &r, &mut out);
    full(&mut wb, "full_iteration", &mut out);
    full(&mut wb, "full_iteration2", &mut out);
    let r = set_on(&mut wb, s2, 30, 0, "12");
    dump(&wb, "iteration_edit", &r, &mut out);
    full(&mut wb, "full_iteration3", &mut out);
    if let Err(e) = wb.check_invariants() {
        panic!("persistent {persistent}: {e}");
    }
    let host_log = host.log.lock().unwrap().clone();
    Run {
        out,
        host: host_log,
        runs: wb.book().calc.stats.persistent_runs,
    }
}

fn compare(pool: &rayon::ThreadPool) {
    let on = pool.install(|| run(true));
    let off = pool.install(|| run(false));
    assert_eq!(off.runs, 0, "the reference arm runs no persistent levels");
    assert!(on.runs >= 8, "persistent runs ({})", on.runs);
    assert_eq!(on.out.len(), off.out.len(), "log size");
    for (a, b) in on.out.iter().zip(&off.out) {
        assert_eq!(a, b);
    }
    assert_eq!(on.host, off.host, "host calls");
}

#[test]
fn persistent_levels_equal_level_tasks_one_worker() {
    compare(
        &rayon::ThreadPoolBuilder::new()
            .num_threads(1)
            .build()
            .unwrap(),
    );
}

#[test]
fn persistent_levels_equal_level_tasks_all_threads() {
    compare(&rayon::ThreadPoolBuilder::new().build().unwrap());
}

#[test]
fn persistent_runs_side_by_side() {
    let pool = rayon::ThreadPoolBuilder::new()
        .num_threads(4)
        .build()
        .unwrap();
    let base = pool.install(|| run(true)).out;
    let outs: Vec<Vec<String>> = pool.install(|| {
        use rayon::prelude::*;
        (0..3).into_par_iter().map(|_| run(true).out).collect()
    });
    for o in outs {
        assert_eq!(o, base);
    }
}
