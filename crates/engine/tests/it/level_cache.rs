use std::sync::{Arc, Mutex};

use xlcalc::Workbook;
use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
use xlcalc_core::address::{CellAddr, Rect};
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

fn run(cache: bool) -> (Vec<String>, Vec<String>, u64) {
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.options().no_level_cache = !cache);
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
    for r in 0..N {
        let n = r + 1;
        set(&mut wb, r, 0, &format!("{}", r as f64 * 0.37 + 1.0));
        set(&mut wb, r, 1, &format!("=A{n}*2+1"));
        set(&mut wb, r, 2, &format!("=B{n}+A{n}"));
        set(&mut wb, r, 3, &format!("=IF(C{n}>500,C{n}*1.5,B{n}/3)"));
        set(&mut wb, r, 4, &format!("=TEXT(D{n},\"0.00\")&\"x\""));
    }

    set(&mut wb, 0, 11, "7");
    set(&mut wb, 1, 11, "1");
    set(&mut wb, 0, 12, "=INDIRECT(\"A\"&L1)*2");
    wb.define_name("rng", "=Sheet1!$A$1:$C$3000", None).unwrap();
    set(&mut wb, 1, 12, "=INDEX(rng,L1,L2)+1");
    set(&mut wb, 2, 12, "=SUM(D1:D3000)");

    set(&mut wb, 2, 11, "1e9");
    set(&mut wb, 18, 13, "=IF(D1>L3,DOUBLEIT(D1),0)");
    set(&mut wb, 3, 11, "1");
    set(&mut wb, 19, 13, "=IF(L4=1,B1,B1:B2)");
    set(&mut wb, 20, 13, "5");

    set(&mut wb, 0, 14, "h1");
    set(&mut wb, 0, 15, "h2");
    for r in 1..5 {
        set(&mut wb, r, 14, &format!("{r}"));
    }
    wb.add_table("T1", s, Rect::new(0, 14, 4, 15)).unwrap();
    set(&mut wb, 1, 15, "=[@h1]*2");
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
    full(&mut wb, "full_edit2", &mut out);
    let r = set(&mut wb, 4, 10, "=B5*3");
    dump(&wb, "insert", &r, &mut out);
    full(&mut wb, "full_insert", &mut out);
    full(&mut wb, "full_insert2", &mut out);
    let r = wb.define_name("k", "=Sheet1!$C$7", None).unwrap();
    dump(&wb, "name", &r, &mut out);
    let r = set(&mut wb, 5, 10, "=k+1");
    dump(&wb, "name_use", &r, &mut out);
    full(&mut wb, "full_name", &mut out);
    full(&mut wb, "full_name2", &mut out);
    let r = set(&mut wb, 0, 11, "20");
    dump(&wb, "indirect", &r, &mut out);
    full(&mut wb, "full_indirect", &mut out);

    let r = set(&mut wb, 1, 11, "3");
    dump(&wb, "dynamic", &r, &mut out);
    full(&mut wb, "full_dynamic", &mut out);
    full(&mut wb, "full_dynamic2", &mut out);
    let r = set(&mut wb, 1, 11, "1");
    dump(&wb, "dynamic_back", &r, &mut out);
    full(&mut wb, "full_dynamic_back", &mut out);
    full(&mut wb, "full_dynamic_back2", &mut out);
    wb.add_sheet("S2").unwrap();
    full(&mut wb, "full_sheet", &mut out);
    full(&mut wb, "full_sheet2", &mut out);
    let r = wb.insert_rows(s, 100, 2).unwrap();
    dump(&wb, "rows", &r, &mut out);
    full(&mut wb, "full_rows", &mut out);
    full(&mut wb, "full_rows2", &mut out);
    let r = wb.resize_table("T1", Rect::new(0, 14, 6, 15)).unwrap();
    dump(&wb, "table", &r, &mut out);
    full(&mut wb, "full_table", &mut out);
    full(&mut wb, "full_table2", &mut out);

    let r = set(&mut wb, 2, 11, "0");
    dump(&wb, "unstored", &r, &mut out);
    full(&mut wb, "full_unstored", &mut out);
    full(&mut wb, "full_unstored2", &mut out);
    let r = set(&mut wb, 2, 11, "1e9");
    dump(&wb, "unstored_back", &r, &mut out);
    full(&mut wb, "full_unstored_back", &mut out);

    let r = set(&mut wb, 3, 11, "2");
    dump(&wb, "array", &r, &mut out);
    full(&mut wb, "full_array", &mut out);
    full(&mut wb, "full_array2", &mut out);
    let r = set(&mut wb, 3, 11, "1");
    dump(&wb, "array_back", &r, &mut out);
    full(&mut wb, "full_array_back", &mut out);
    full(&mut wb, "full_array_back2", &mut out);

    let r = wb.set_precision_as_displayed(true);
    dump(&wb, "precision", &r, &mut out);
    full(&mut wb, "full_precision", &mut out);
    let r = wb.set_precision_as_displayed(false);
    dump(&wb, "precision_off", &r, &mut out);
    full(&mut wb, "full_precision_off", &mut out);
    full(&mut wb, "full_precision_off2", &mut out);

    for r in 0..8 {
        set(&mut wb, r, 6, &format!("=DOUBLEIT(C{})", r + 1));
    }
    full(&mut wb, "full_host", &mut out);
    full(&mut wb, "full_host2", &mut out);
    if let Err(e) = wb.check_invariants() {
        panic!("cache {cache}: {e}");
    }
    let host_log = host.log.lock().unwrap().clone();
    (out, host_log, wb.book().calc.stats.level_cache_hits)
}

#[test]
fn same_with_and_without() {
    let (on, on_host, hits) = run(true);
    let (off, off_host, off_hits) = run(false);
    assert_eq!(
        off_hits, 0,
        "the reference arm builds the levels every time"
    );
    assert!(hits >= 6, "the kept levels were used ({hits} times)");
    assert_eq!(on.len(), off.len(), "log size");
    for (a, b) in on.iter().zip(&off) {
        assert_eq!(a, b);
    }
    assert_eq!(on_host, off_host, "host calls");
}

fn run_narrow(cache: bool) -> (Vec<String>, u64) {
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.options().no_level_cache = !cache);
    wb.settings_edit(|e| e.set_threads(0));
    let s = wb.model().sheet_at(0).id;
    let mut out = Vec::new();
    wb.set_mode(CalcMode::Manual);
    for r in 0..300u32 {
        wb.set_input(
            CellAddr::new(s, r, 0),
            &format!("{}", r as f64 * 0.5 + 0.25),
        )
        .unwrap();
    }

    for c in 1..=40u32 {
        let prev = match c - 1 {
            p @ 0..=25 => ((b'A' + p as u8) as char).to_string(),
            p => format!("A{}", (b'A' + (p - 26) as u8) as char),
        };
        for r in 0..300u32 {
            let n = r + 1;
            let f = if (r + c) % 9 == 0 {
                format!("=TEXT({prev}{n},\"0.0\")")
            } else {
                format!("=N({prev}{n})*1.0001+A{n}")
            };
            wb.set_input(CellAddr::new(s, r, c), &f).unwrap();
        }
    }
    wb.set_mode(CalcMode::Automatic);
    for k in 0..4 {
        let r = wb.full_recalc();
        dump(&wb, &format!("full{k}"), &r, &mut out);
    }
    let r = wb.set_input(CellAddr::new(s, 3, 0), "7").unwrap();
    dump(&wb, "edit", &r, &mut out);
    for k in 0..2 {
        let r = wb.full_recalc();
        dump(&wb, &format!("after{k}"), &r, &mut out);
    }
    (out, wb.book().calc.stats.level_cache_hits)
}

#[test]
fn narrow_levels_are_kept() {
    let (on, hits) = run_narrow(true);
    let (off, off_hits) = run_narrow(false);
    assert_eq!(off_hits, 0);
    assert!(hits >= 4, "the kept levels were used ({hits} times)");
    assert_eq!(on.len(), off.len(), "log size");
    for (a, b) in on.iter().zip(&off) {
        assert_eq!(a, b);
    }
}
