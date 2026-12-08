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

const N: u32 = 3000;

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

struct Run {
    out: Vec<String>,
    host: Vec<String>,
    fused: u64,
    undone: u64,
}

fn run(fused: bool) -> Run {
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.options().no_fused_store = !fused);
    wb.settings_edit(|e| e.set_threads(0));
    let host = Arc::new(Host::default());

    wb.settings_edit(|e| e.options().no_mtr = true);
    wb.set_function_host(Some(host.clone()));
    let s = wb.model().sheet_at(0).id;
    let a = |r: u32, c: u32| CellAddr::new(s, r, c);
    let set = |wb: &mut Workbook, r: u32, c: u32, f: &str| {
        wb.set_input(a(r, c), f)
            .unwrap_or_else(|e| panic!("{r},{c} := {f}: {e}"))
    };
    let mut out = Vec::new();
    wb.set_mode(CalcMode::Manual);

    set(&mut wb, 0, 11, "1e9");
    set(&mut wb, 1, 11, "1");
    set(&mut wb, 2, 11, "0");
    set(&mut wb, 3, 11, "5");
    set(&mut wb, 0, 12, "=SUM(B1:B3000)");
    set(&mut wb, 1, 12, "=MAX(E1:E3000)");

    set(&mut wb, 2, 12, "=IF(B1>L1,DOUBLEIT(B1),0)");

    set(&mut wb, 3, 12, "=IF(L2=1,B1,IF(L2=3,{7},B1:B2))");

    set(&mut wb, 9, 12, "=IF(L3=1,SUM(B1:INDEX(B1:B3000,L4)),B2)");

    set(&mut wb, 11, 12, "=SUM(E1:INDEX(G1:G3000,L4))");

    set(&mut wb, 0, 13, "=IF(L2=2,B1:B2,B1)");
    set(&mut wb, 9, 13, "=N2+B3");

    set(&mut wb, 10, 12, "=M5+1");
    for r in 0..N {
        let n = r + 1;
        set(&mut wb, r, 0, &format!("{}", r as f64 * 0.37 + 1.0));

        set(&mut wb, r, 1, &format!("=A{n}*2+1"));
        set(&mut wb, r, 2, &format!("=TEXT(B{n},\"0.00\")&\"x\""));
        set(&mut wb, r, 3, &format!("=IF(MOD(ROW(),7)=0,1/0,B{n}/3)"));
        set(&mut wb, r, 4, &format!("=SUM(A{n}:B{n})+IFERROR(D{n},-1)"));
        set(&mut wb, r, 5, &format!("=LEN(C{n})+E{n}"));
    }
    wb.set_mode(CalcMode::Automatic);
    let full = |wb: &mut Workbook, label: &str, out: &mut Vec<String>| {
        let r = wb.full_recalc();
        dump(wb, label, &r, out);
    };
    full(&mut wb, "full1", &mut out);
    full(&mut wb, "full2", &mut out);
    let r = set(&mut wb, 10, 0, "99");
    dump(&wb, "edit", &r, &mut out);
    full(&mut wb, "full_edit", &mut out);

    let r = set(&mut wb, 20, 0, "-5");
    dump(&wb, "edit_neg", &r, &mut out);

    let r = set(&mut wb, 0, 11, "0");
    dump(&wb, "unstored", &r, &mut out);
    full(&mut wb, "full_unstored", &mut out);
    full(&mut wb, "full_unstored2", &mut out);
    let r = set(&mut wb, 0, 11, "1e9");
    dump(&wb, "unstored_back", &r, &mut out);

    let r = set(&mut wb, 2, 11, "1");
    dump(&wb, "deferred", &r, &mut out);
    full(&mut wb, "full_deferred", &mut out);
    full(&mut wb, "full_deferred2", &mut out);
    let r = set(&mut wb, 2, 11, "0");
    dump(&wb, "deferred_back", &r, &mut out);
    full(&mut wb, "full_deferred_back", &mut out);

    let r = set(&mut wb, 1, 11, "3");
    dump(&wb, "array1", &r, &mut out);
    full(&mut wb, "full_array1", &mut out);
    full(&mut wb, "full_array1_2", &mut out);

    wb.set_mode(CalcMode::Manual);
    set(&mut wb, 1, 11, "2");
    full(&mut wb, "full_array_manual", &mut out);
    wb.set_mode(CalcMode::Automatic);
    full(&mut wb, "full_array", &mut out);
    let r = set(&mut wb, 5, 0, "7");
    dump(&wb, "array_edit", &r, &mut out);
    let r = set(&mut wb, 1, 11, "1");
    dump(&wb, "array_back", &r, &mut out);
    full(&mut wb, "full_array_back", &mut out);
    full(&mut wb, "full_array_back2", &mut out);

    set(&mut wb, 0, 14, "=O2/2+1");
    set(&mut wb, 1, 14, "=O1/2+1");
    let r = wb.set_iteration(true, Some(50), Some(0.0001));
    dump(&wb, "iteration", &r, &mut out);
    full(&mut wb, "full_iteration", &mut out);
    let r = set(&mut wb, 30, 0, "12");
    dump(&wb, "iteration_edit", &r, &mut out);
    full(&mut wb, "full_iteration2", &mut out);
    if let Err(e) = wb.check_invariants() {
        panic!("fused {fused}: {e}");
    }
    let host_log = host.log.lock().unwrap().clone();
    let stats = &wb.book().calc.stats;
    Run {
        out,
        host: host_log,
        fused: stats.fused_levels,
        undone: stats.fused_undone,
    }
}

fn compare(pool: &rayon::ThreadPool) {
    let on = pool.install(|| run(true));
    let off = pool.install(|| run(false));
    assert_eq!(off.fused + off.undone, 0, "the reference arm never fuses");
    assert!(on.fused >= 6, "fused levels stored ({})", on.fused);
    assert!(on.undone >= 1, "fused levels undone ({})", on.undone);
    assert_eq!(on.out.len(), off.out.len(), "log size");
    for (a, b) in on.out.iter().zip(&off.out) {
        assert_eq!(a, b);
    }
    assert_eq!(on.host, off.host, "host calls");
}

#[test]
fn fused_store_equals_fast_store_one_worker() {
    compare(
        &rayon::ThreadPoolBuilder::new()
            .num_threads(1)
            .build()
            .unwrap(),
    );
}

#[test]
fn fused_store_equals_fast_store_all_threads() {
    compare(&rayon::ThreadPoolBuilder::new().build().unwrap());
}
