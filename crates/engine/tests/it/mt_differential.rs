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
            "DOUBLEIT" => ParamKind::Value,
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
        match args.first() {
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
                let at = cx.view().caller();
                self.log
                    .lock()
                    .unwrap()
                    .push(format!("{name}@{},{} {seen:?}", at.row, at.col));
                Ok(Value::Number(sum))
            }
            Some(Arg::Value(Value::Number(n))) => {
                self.log.lock().unwrap().push(format!("{name} {n}"));
                Ok(Value::Number(n * 2.0))
            }
            _ => Err(RuntimeError),
        }
    }
}

struct Outcome {
    values: Vec<String>,
    reports: Vec<String>,
    host_log: Vec<String>,

    par_hits: u64,

    chains: Vec<String>,
}

fn chain(wb: &Workbook) -> String {
    let m = wb.model();
    let mut ids: Vec<_> = m.formula_ids().collect();
    ids.sort_by_key(|&f| m.hot(f).seq);
    ids.iter()
        .map(|&f| {
            let a = m.formula(f).addr;
            format!("{},{}", a.row, a.col)
        })
        .collect::<Vec<_>>()
        .join(" ")
}

fn dump(wb: &Workbook) -> Vec<String> {
    let mut out = Vec::new();
    for (i, sh) in wb.model().sheets().enumerate() {
        let id = sh.id;
        if let Some(rc) = wb.model().used_range(id) {
            for r in rc.r0..=rc.r1 {
                for c in rc.c0..=rc.c1 {
                    out.push(format!(
                        "{i}!{r},{c}={:?}",
                        wb.book().value(CellAddr::new(id, r, c))
                    ));
                }
            }
        }
    }
    out
}

type Rec<'a> = &'a mut dyn FnMut(&Workbook, &str, &RecalcReport);
type Script = dyn Fn(&mut Workbook, Rec);

fn mtr(script: impl Fn(&mut Workbook, Rec)) -> impl Fn(&mut Workbook, Rec) {
    move |wb, rec| {
        wb.settings_edit(|e| e.options().no_mtr = false);
        script(wb, rec);
    }
}

fn run(threads: usize, script: &Script, sorted: bool) -> Outcome {
    run_early(threads, script, sorted, true).0
}

fn run_early(threads: usize, script: &Script, sorted: bool, early: bool) -> (Outcome, u64) {
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.options().walk_check = true);
    wb.settings_edit(|e| e.options().no_early_aggregates = !early);
    wb.settings_edit(|e| e.options().no_mtr = true);
    wb.settings_edit(|e| e.set_threads(threads));
    let host = Arc::new(Host::default());
    wb.set_function_host(Some(host.clone()));
    let mut reports = Vec::new();
    let mut values = Vec::new();
    let mut chains = Vec::new();
    script(&mut wb, &mut |wb, label, r| {
        chains.push(format!("{label}: {}", chain(wb)));
        if let Err(e) = wb.check_invariants() {
            panic!("{label} ({threads} threads): {e}");
        }
        let mut changed = r.changed.clone();
        if sorted {
            changed.sort();
        }
        reports.push(format!(
            "{label}: evals={} changed={:?} circ={:?} sheets={:?}",
            r.evaluations, changed, r.circular, r.sheets
        ));
        values.extend(dump(wb).into_iter().map(|v| format!("{label}/{v}")));
    });
    let host_log = host.log.lock().unwrap().clone();
    let early = wb.book().calc.stats.early_aggregates;
    (
        Outcome {
            values,
            reports,
            host_log,
            par_hits: wb.book().calc.stats.par_hits,
            chains,
        },
        early,
    )
}

fn same(name: &str, script: &Script) {
    same_with(name, script, false);
}

fn same_with(name: &str, script: &Script, sorted: bool) {
    let one = run(1, script, sorted);
    let many = run(0, script, sorted);
    let mut bad = Vec::new();
    if one.host_log != many.host_log {
        bad.push(format!(
            "host log {} vs {} calls",
            one.host_log.len(),
            many.host_log.len()
        ));
    }
    if one.values != many.values {
        let n = one
            .values
            .iter()
            .zip(&many.values)
            .filter(|(a, b)| a != b)
            .count();
        bad.push(format!("{n} differing values"));
    }
    let evals = |o: &Outcome| -> Vec<String> {
        o.reports
            .iter()
            .map(|s| s.split(" changed=").next().unwrap().to_string())
            .collect()
    };
    if evals(&one) != evals(&many) {
        bad.push(format!("evals {:?} vs {:?}", evals(&one), evals(&many)));
    }
    if one.reports != many.reports {
        bad.push("report order/contents".to_string());
    }
    if one.chains != many.chains {
        bad.push("chain order".to_string());
    }
    eprintln!("{name}: {bad:?}");
    assert_eq!(one.values.len(), many.values.len(), "{name}: size");
    for (a, b) in one.values.iter().zip(&many.values) {
        assert_eq!(a, b, "{name}");
    }
    for (a, b) in one.reports.iter().zip(&many.reports) {
        let head = |s: &str| s.split(" changed=").next().unwrap().to_string();
        assert_eq!(head(a), head(b), "{name}: evaluation count");
    }
    assert_eq!(
        one.reports.len(),
        many.reports.len(),
        "{name}: report count"
    );
    for (a, b) in one.reports.iter().zip(&many.reports) {
        if a != b {
            let (la, lb) = (a.len(), b.len());
            let at = a
                .bytes()
                .zip(b.bytes())
                .position(|(x, y)| x != y)
                .unwrap_or(0);
            let w = |s: &str| s[at.saturating_sub(40)..(at + 120).min(s.len())].to_string();
            panic!(
                "{name}: reports differ ({la} vs {lb}) at {at}:\n{}\n{}",
                w(a),
                w(b)
            );
        }
    }
    assert_eq!(one.host_log, many.host_log, "{name}: host call order");
}

fn same_chain(name: &str, script: &Script) {
    same(name, script);
    let one = run(1, script, false);
    let many = run(0, script, false);
    assert!(many.par_hits > 0, "{name}: the parallel phase ran");
    for (a, b) in one.chains.iter().zip(&many.chains) {
        assert!(
            a == b,
            "{name}: chain order differs:
{a:.300}
{b:.300}"
        );
    }
}

const N: u32 = 3000;

fn set(wb: &mut Workbook, s: SheetId, r: u32, c: u32, f: &str) {
    wb.set_input(CellAddr::new(s, r, c), f)
        .unwrap_or_else(|e| panic!("{r},{c} := {f}: {e}"));
}

fn scenario(extra: impl Fn(&mut Workbook, SheetId) + 'static) -> impl Fn(&mut Workbook, Rec) {
    move |wb, rec| {
        let s = wb.model().sheet_at(0).id;
        wb.set_mode(CalcMode::Manual);
        for r in 0..N {
            set(wb, s, r, 0, &format!("{}", r as f64 * 0.37 + 1.0));
            set(wb, s, r, 1, &format!("=A{0}*2+1", r + 1));
            set(wb, s, r, 2, &format!("=B{0}+A{0}", r + 1));
        }
        extra(wb, s);
        wb.set_mode(CalcMode::Automatic);
        let r = wb.full_recalc();
        rec(wb, "full", &r);
        let r = wb.set_input(CellAddr::new(s, 10, 0), "99").unwrap();
        rec(wb, "edit", &r);
        let r = wb.set_input(CellAddr::new(s, 0, 0), "5").unwrap();
        rec(wb, "edit0", &r);
        let r = wb.full_recalc();
        rec(wb, "full2", &r);
    }
}

#[test]
fn plain() {
    same("plain", &scenario(|_, _| {}));
}

fn heavy_script(dependent: bool) -> impl Fn(&mut Workbook, Rec) {
    move |wb: &mut Workbook, rec: Rec| {
        let s = wb.model().sheet_at(0).id;
        wb.set_mode(CalcMode::Manual);
        for r in 0..12_000u32 {
            set(wb, s, r, 3, &format!("{}", r % 17));
            set(wb, s, r, 4, &format!("{}", (r % 5) as f64 * 0.5));
        }
        for k in 0..40u32 {
            set(
                wb,
                s,
                k,
                6,
                &format!("=SUMIF($D$1:$D$12000,{k},$E$1:$E$12000)"),
            );
            set(
                wb,
                s,
                k,
                7,
                &format!("=COUNTIF($D$1:$D$12000,\">{k}\")&\"x\""),
            );
            if dependent {
                set(wb, s, k, 8, &format!("=IF(G{0}>5,1/0,H{0})", k + 1));
            }
        }
        wb.set_mode(CalcMode::Automatic);
        let r = wb.full_recalc();
        rec(wb, "full", &r);
        let r = wb.set_input(CellAddr::new(s, 5, 3), "99").unwrap();
        rec(wb, "edit", &r);
        let r = wb.set_input(CellAddr::new(s, 7, 4), "3").unwrap();
        rec(wb, "edit2", &r);
        let r = wb.full_recalc();
        rec(wb, "full2", &r);
    }
}

#[test]
fn heavy_small_sets() {
    same("heavy_small_sets", &heavy_script(false));
}

#[test]
fn heavy_small_sets_with_readers() {
    same("heavy_small_sets_with_readers", &heavy_script(true));
}

#[test]
fn mixed_text_and_aggregates() {
    same(
        "mixed",
        &scenario(|wb, s| {
            for r in 0..N {
                let n = r + 1;
                set(wb, s, r, 3, &format!("=IF(A{n}>500,A{n}*1.5,A{n}/3)"));
                set(wb, s, r, 4, &format!("=TEXT(D{n},\"0.00\")&\"x\""));
                set(wb, s, r, 6, &format!("=TEXT(1/(A{n}-A{n}),\"0\")"));
                set(
                    wb,
                    s,
                    r,
                    7,
                    &format!("=\"k\"&TEXT(A{n},\"yyyy-mm-dd\")&\"!\""),
                );
            }
        }),
    );
}

#[test]
fn shared_text_literals_and_array_constants() {
    same_with(
        "literals",
        &scenario(|wb, s| {
            for r in 0..N {
                let n = r + 1;
                let k = r % 80;
                set(
                    wb,
                    s,
                    r,
                    3,
                    &format!("=SUBSTITUTE(\"k\"&A{n},\"k\",\"key\")"),
                );
                set(
                    wb,
                    s,
                    r,
                    4,
                    &format!("=IFERROR(FIND(\"1\",D{n}),0)+SEARCH(\"K\",D{n})"),
                );
                set(
                    wb,
                    s,
                    r,
                    5,
                    &format!("=TEXTJOIN(\",\",TRUE,A{n}:C{n},\"t{k}\")"),
                );
                set(
                    wb,
                    s,
                    r,
                    6,
                    &format!("=IF(A{n}>500,\"big\",\"small\")&\"-\"&B{n}"),
                );
                set(
                    wb,
                    s,
                    r,
                    7,
                    &format!("=SUM(A{n}*{{1,2,3}})+LOOKUP(2,{{1,2,3}},{{\"a\",\"b\",\"c\"}})&\"\""),
                );
                set(
                    wb,
                    s,
                    r,
                    8,
                    &format!("=TEXTBEFORE(D{n}&\"|x{k}\",\"|\")&\"lit{k}\""),
                );
                set(wb, s, r, 9, &format!("=IF(A{n}>500,\"\",\"s{k}\")"));
            }
        }),
        true,
    );
}

#[test]
fn mixed_text_with_aggregates() {
    same(
        "mixed_aggregates",
        &scenario(|wb, s| {
            for r in 0..N {
                let n = r + 1;
                set(wb, s, r, 3, &format!("=IF(A{n}>500,A{n}*1.5,A{n}/3)"));
                set(wb, s, r, 4, &format!("=TEXT(D{n},\"0.00\")&\"x\""));
            }
            set(wb, s, 0, 9, "=SUMIF(A1:A3000,\">500\",D1:D3000)");
            set(wb, s, 1, 9, "=COUNTIF(E1:E3000,\"1*\")");
        }),
    );
}

#[test]
fn numeric_with_aggregates() {
    same(
        "numeric_aggregates",
        &scenario(|wb, s| {
            for r in 0..N {
                let n = r + 1;
                set(wb, s, r, 3, &format!("=IF(A{n}>500,A{n}*1.5,A{n}/3)"));
            }
            set(wb, s, 0, 9, "=SUMIF(A1:A3000,\">500\",D1:D3000)");
        }),
    );
}

#[test]
fn cycles() {
    same(
        "cycles",
        &scenario(|wb, s| {
            set(wb, s, 0, 5, "=G1+1");
            set(wb, s, 0, 6, "=F1+A1");
            set(wb, s, 1, 5, "=F1*2");
            set(wb, s, 2, 5, "=SUM(F1:F2)");
            for r in 3..300 {
                set(wb, s, r, 5, &format!("=C{}+F3", r + 1));
            }
            set(wb, s, 400, 7, "=C401+H402");
            set(wb, s, 401, 7, "=H401*0.5");
        }),
    );
}

#[test]
fn spills() {
    same(
        "spills",
        &scenario(|wb, s| {
            set(wb, s, 0, 8, "=SEQUENCE(A1+3)");
            set(wb, s, 0, 9, "=SUM(I1:I20)");
            for r in 1..200 {
                set(wb, s, r, 9, &format!("=I{}+C{}", r + 1, r + 1));
            }
            set(wb, s, 5, 10, "=TRANSPOSE(A1:A5)");
            set(wb, s, 7, 11, "=K8#");
            set(wb, s, 0, 12, "=SEQUENCE(4)");
            set(wb, s, 2, 12, "blocker");
            set(wb, s, 0, 13, "=M1+1");
        }),
    );
}

fn col_name(c: u32) -> String {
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

#[test]
fn narrow_deep_levels() {
    same_chain("narrow_deep_levels", &|wb: &mut Workbook, rec: Rec| {
        let s = wb.model().sheet_at(0).id;
        wb.set_mode(CalcMode::Manual);
        for r in 0..300 {
            set(wb, s, r, 0, &format!("{}", r as f64 * 0.37 + 1.0));
        }
        for c in 1..=30u32 {
            let prev = col_name(c - 1);
            for r in 0..300 {
                let n = r + 1;
                set(
                        wb,
                        s,
                        r,
                        c,
                        &format!(
                            "=IF(MOD(ROW()+{c},7)=0,TEXT({prev}{n},\"0.0\"),                             IF(MOD(ROW()+{c},13)=0,{prev}{n}/0,                             IFERROR({prev}{n}*1.0001,A{n})+A{n}))"
                        ),
                    );
            }
        }

        set(wb, s, 0, 40, "=IF($A$1=5,P1:P2,P1)");
        set(wb, s, 1, 40, "blk");
        set(wb, s, 0, 41, "=AO1&\"x\"");
        wb.set_mode(CalcMode::Automatic);
        for k in 0..3 {
            let r = wb.full_recalc();
            rec(wb, &format!("full{k}"), &r);
        }
        let r = wb.set_input(CellAddr::new(s, 10, 0), "99").unwrap();
        rec(wb, "edit", &r);
        let r = wb.set_input(CellAddr::new(s, 0, 0), "5").unwrap();
        rec(wb, "edit0", &r);
        for k in 0..2 {
            let r = wb.full_recalc();
            rec(wb, &format!("array{k}"), &r);
        }
        let r = wb.set_input(CellAddr::new(s, 0, 0), "1").unwrap();
        rec(wb, "edit_back", &r);
        for k in 0..2 {
            let r = wb.full_recalc();
            rec(wb, &format!("back{k}"), &r);
        }
    });
}

#[test]
#[ignore = "known divergence from one thread: RAND draws differ after the first edit (the draw stream is consumed in a different order or count)"]
fn volatile_chains() {
    same(
        "volatile",
        &scenario(|wb, s| {
            for r in 0..400 {
                set(wb, s, r, 14, &format!("=RAND()+C{}", r + 1));
                set(wb, s, r, 15, &format!("=O{}*2+RAND()", r + 1));
            }
            set(wb, s, 0, 16, "=SUM(O1:P400)");
            set(wb, s, 1, 16, "=NOW()-NOW()");
        }),
    );
}

#[test]
#[ignore = "known divergence from one thread: host-call count and evaluation count differ: the single-thread walk restarts interrupted formulas, the parallel phase orders statically"]
fn host_calls() {
    same("host", &host_calls_script());
}

fn host_calls_script() -> impl Fn(&mut Workbook, Rec) {
    scenario(|wb, s| {
        for r in 0..500 {
            set(wb, s, r, 17, &format!("=DOUBLEIT(A{})+B{}", r + 1, r + 1));
        }
        for r in 0..300 {
            set(wb, s, r, 18, &format!("=R{}+DOUBLEIT(C{})", r + 1, r + 1));
        }
    })
}

#[test]
#[ignore = "known divergence from one thread: evaluation count differs: single thread re-evaluates restarted formulas (7710 vs 6800)"]
fn wide_ranges_and_dynamic_refs() {
    same(
        "wide",
        &scenario(|wb, s| {
            for r in 0..200 {
                set(wb, s, r, 19, &format!("=SUM(C1:C{})", 100 + r * 10));
                set(wb, s, r, 20, &format!("=INDEX(C:C,{})+SUM(B:B)", r + 1));
                set(
                    wb,
                    s,
                    r,
                    21,
                    &format!("=INDIRECT(\"C{}\")+OFFSET(A1,{},1)", r + 1, r),
                );
                set(wb, s, r, 22, &format!("=SUMIF(A1:A{},\">5\")", 200 + r));
            }
        }),
    );
}

#[test]
#[ignore = "known divergence from one thread: RAND values and host-call count differ"]
fn everything_at_once() {
    same("all", &everything_script());
}

fn everything_script() -> impl Fn(&mut Workbook, Rec) {
    scenario(|wb, s| {
        set(wb, s, 0, 5, "=G1+1");
        set(wb, s, 0, 6, "=F1+A1");
        set(wb, s, 0, 8, "=SEQUENCE(A1+3)");
        for r in 1..300 {
            set(wb, s, r, 9, &format!("=I{}+C{}+RAND()", r + 1, r + 1));
            set(wb, s, r, 17, &format!("=DOUBLEIT(A{})+J{}", r + 1, r + 1));
            set(wb, s, r, 19, &format!("=SUM(C1:C{})+R{}", 100 + r, r + 1));
        }
    })
}

#[test]
fn host_calls_mtr() {
    same("host", &mtr(host_calls_script()));
}

#[test]
fn everything_at_once_mtr() {
    same("all", &mtr(everything_script()));
}

#[test]
fn iterative() {
    same(
        "iterative",
        &scenario(|wb, s| {
            wb.set_iteration_enabled(true);
            set(wb, s, 0, 5, "=G1+1");
            set(wb, s, 0, 6, "=F1*0.5+A1");
        }),
    );
}

fn big_criteria_script(formulas: bool, error_row: Option<u32>) -> impl Fn(&mut Workbook, Rec) {
    move |wb: &mut Workbook, rec: Rec| {
        const ROWS: u32 = 40_000;
        let s = wb.model().sheet_at(0).id;
        wb.set_mode(CalcMode::Manual);
        for r in 0..ROWS {
            let n = r + 1;
            if r % 97 == 0 {
                set(wb, s, r, 0, "txt");
            } else if r % 101 != 0 {
                set(wb, s, r, 0, &format!("{}", (r % 17) as f64 * 0.1 + 0.05));
            }
            set(wb, s, r, 5, &format!("t{}", r % 7));
            if formulas {
                set(wb, s, r, 3, &format!("=ROUND(A{n}*0,0)+{}", r % 17));
                set(
                    wb,
                    s,
                    r,
                    4,
                    &format!("=IF(MOD({r},89)=0,\"s\",{}*0.37+1/3)", r % 5),
                );
            } else {
                set(wb, s, r, 3, &format!("{}", r % 17));
                if r % 89 == 0 {
                    set(wb, s, r, 4, "s");
                } else {
                    set(
                        wb,
                        s,
                        r,
                        4,
                        &format!("{}", (r % 5) as f64 * 0.37 + 1.0 / 3.0),
                    );
                }
            }
        }
        if let Some(e) = error_row {
            set(wb, s, e, 4, "=1/0");
        }
        for k in 0..24u32 {
            let d = format!("$D$1:$D${ROWS}");
            let e = format!("$E$1:$E${ROWS}");
            let f = format!("$F$1:$F${ROWS}");
            let fs = [
                format!("=SUMIF({d},{k},{e})"),
                format!("=SUMIF({d},\">{k}\",{e})"),
                format!("=COUNTIF({d},\"<={k}\")"),
                format!("=COUNTIF({f},\"t{}*\")", k % 7),
                format!("=AVERAGEIF({d},\">{k}\",{e})"),
                format!("=MAXIFS({e},{d},\">{k}\")"),
                format!("=MINIFS({e},{d},\"<>{k}\",{f},\"t?\")"),
                format!("=COUNTIFS({d},\">{k}\",{f},\"t*\")"),
                format!("=SUMIFS({e},{f},\"t{}\",{d},\"<{}\")", k % 7, k + 3),
                format!("=SUMIF($A$1:$A${ROWS},\">0.5\",{e})"),
            ];
            for (j, f) in fs.iter().enumerate() {
                set(wb, s, k, 7 + j as u32, f);
            }
        }
        wb.set_mode(CalcMode::Automatic);
        let r = wb.full_recalc();
        rec(wb, "full", &r);
        let r = wb.set_input(CellAddr::new(s, 20_000, 3), "3").unwrap();
        rec(wb, "edit", &r);
        let r = wb.set_input(CellAddr::new(s, 39_999, 4), "2.5").unwrap();
        rec(wb, "edit2", &r);
        let r = wb.full_recalc();
        rec(wb, "full2", &r);
    }
}

#[test]
fn big_criteria_constants() {
    same("big_criteria_constants", &big_criteria_script(false, None));
}

#[test]
fn big_criteria_formulas() {
    same_with(
        "big_criteria_formulas",
        &big_criteria_script(true, None),
        true,
    );
}

#[test]
fn big_criteria_error_value() {
    same(
        "big_criteria_error_value",
        &big_criteria_script(false, Some(33_000)),
    );
}

#[test]
fn big_criteria_error_value_formulas() {
    same_with(
        "big_criteria_error_value_formulas",
        &big_criteria_script(true, Some(33_000)),
        true,
    );
}

fn early_script(edit_col: u32, before: bool) -> impl Fn(&mut Workbook, Rec) {
    move |wb: &mut Workbook, rec: Rec| {
        const ROWS: u32 = 12_000;
        let s = wb.model().sheet_at(0).id;
        wb.set_mode(CalcMode::Manual);
        let first = [
            "=SUMIF($A$1:$A$12000,\">500\",$B$1:$B$12000)",
            "=COUNTIF($C$1:$C$12000,\"1*\")",
            "=SUMIF($D$1:$D$12000,\">3\",$A$1:$A$12000)",
        ];
        if before {
            for (k, f) in first.iter().enumerate() {
                set(wb, s, k as u32, 9, f);
            }
        }
        for r in 0..ROWS {
            let n = r + 1;
            set(wb, s, r, 0, &format!("{}", (r % 977) as f64 * 1.25));
            set(wb, s, r, 1, &format!("=IF(A{n}>500,A{n}*1.5,A{n}/3)"));
            set(wb, s, r, 2, &format!("=TEXT(B{n},\"0.00\")&\"x\""));
            set(wb, s, r, 3, &format!("=LEN(C{n})+B{n}/1000"));
        }
        if !before {
            for (k, f) in first.iter().enumerate() {
                set(wb, s, k as u32, 9, f);
            }
        }
        let aggs = [
            "=COUNTIF($B$1:$B$12000,\">100\")",
            "=SUMIF($C$1:$C$12000,\"2*\",$B$1:$B$12000)",
            "=COUNTIF($D$1:$D$12000,\"<8\")&\"n\"",
            "=SUMIFS($B$1:$B$12000,$A$1:$A$12000,\">100\",$B$1:$B$12000,\"<900\")",
        ];
        for (k, f) in aggs.iter().enumerate() {
            set(wb, s, k as u32, 10, f);
        }
        wb.set_mode(CalcMode::Automatic);
        let r = wb.full_recalc();
        rec(wb, "full", &r);
        let r = wb.set_input(CellAddr::new(s, 77, edit_col), "640").unwrap();
        rec(wb, "edit", &r);
        let r = wb.full_recalc();
        rec(wb, "full2", &r);
        let r = wb.full_recalc();
        rec(wb, "full3", &r);
    }
}

fn early_same(name: &str, script: &Script) {
    let (off, none) = run_early(0, script, false, false);
    let (on, used) = run_early(0, script, false, true);
    assert_eq!(none, 0, "{name}: nothing early when switched off");
    assert!(used > 0, "{name}: the early evaluation ran");
    assert_eq!(off.reports, on.reports, "{name}: reports and changed order");
    assert_eq!(off.values, on.values, "{name}: values");
    assert_eq!(off.host_log, on.host_log, "{name}: host calls");
}

#[test]
fn early_aggregates_entered_before() {
    early_same("early_aggregates_entered_before", &early_script(0, true));
}

#[test]
fn early_aggregates_entered_after() {
    early_same("early_aggregates_entered_after", &early_script(0, false));
}

#[test]
fn early_aggregates_formula_edit() {
    early_same("early_aggregates_formula_edit", &early_script(1, false));
}

fn requeue_script(c_formula: &'static str) -> impl Fn(&mut Workbook, Rec) {
    move |wb: &mut Workbook, rec: Rec| {
        const ROWS: u32 = 3000;
        let s = wb.model().sheet_at(0).id;
        wb.set_mode(CalcMode::Manual);
        for r in 0..ROWS {
            let n = r + 1;
            set(wb, s, r, 0, &format!("{}", (r % 977) as f64 * 1.25));
            set(wb, s, r, 1, &format!("=IF(A{n}>500,A{n}*1.5,A{n}/3)"));
            set(wb, s, r, 2, &c_formula.replace("{n}", &n.to_string()));
            set(wb, s, r, 3, &format!("=LEN(C{n})+B{n}/1000"));
        }
        set(wb, s, 1, 10, "=SUMIF($C$1:$C$3000,\"2*\",$B$1:$B$3000)");
        rec(wb, "entered", &RecalcReport::default());
        wb.set_mode(CalcMode::Automatic);
        rec(wb, "auto", &RecalcReport::default());
        let r = wb.full_recalc();
        rec(wb, "full", &r);
        let r = wb.set_input(CellAddr::new(s, 77, 0), "640").unwrap();
        rec(wb, "edit", &r);
        let r = wb.full_recalc();
        rec(wb, "full2", &r);
    }
}

#[test]
fn host_call_requeue_under_aggregate() {
    let script = mtr(requeue_script("=DOUBLEIT(A{n})&TEXT(B{n},\"0.00\")"));
    same("requeue_udf", &script);

    let one = run(1, &script, false);
    assert_eq!(
        one.host_log.len(),
        3000 + 3000 + 3000 + 1 + 3000,
        "UDF calls"
    );
}

fn iteration_script(udf_readers: bool) -> impl Fn(&mut Workbook, Rec) {
    move |wb: &mut Workbook, rec: Rec| {
        let s = wb.model().sheet_at(0).id;
        wb.add_sheet("Sheet2").unwrap();
        let s2 = wb.model().sheet_at(1).id;
        wb.set_mode(CalcMode::Manual);
        wb.set_iteration_enabled(true);
        for r in 0..N {
            set(wb, s, r, 0, &format!("{}", r as f64 * 0.37 + 1.0));
            set(wb, s, r, 1, &format!("=A{0}*2+1", r + 1));
            set(wb, s, r, 2, &format!("=B{0}+A{0}", r + 1));
        }

        set(wb, s, 0, 5, "=G1*0.5+1");
        set(wb, s, 0, 6, "=F1*0.5+A1");
        set(wb, s, 1, 5, "=SUM(F1:G1)");
        for r in 2..300 {
            set(wb, s, r, 5, &format!("=C{}+F{}", r + 1, r));
        }

        set(wb, s, 0, 7, "=I1+1");
        set(wb, s, 0, 8, "=H1+A2");

        set(wb, s, 0, 9, "=K1*0.5+OFFSET(A1,2,0)");
        set(wb, s, 0, 10, "=J1*0.25+1");
        set(wb, s, 0, 11, "=DOUBLEIT(M1)*0.1+1");
        set(wb, s, 0, 12, "=L1*0.5+B3");
        set(wb, s, 1, 12, "=DOUBLEIT(L1)+C5");

        set(wb, s, 0, 13, "=Sheet2!C1*0.5+1");
        set(wb, s2, 0, 2, "=Sheet1!N1*0.5+Sheet1!A3");
        set(wb, s2, 0, 0, "=Sheet1!F1+B1");
        set(wb, s2, 0, 1, "=A1*0.3");
        for r in 1..600 {
            set(wb, s2, r, 3, &format!("=Sheet1!C{0}*2+Sheet1!B{0}", r + 1));
        }
        if udf_readers {
            for r in 0..300 {
                set(wb, s, r, 15, &format!("=DOUBLEIT(C{})+B{}", r + 1, r + 1));
            }
        }
        set(wb, s, 0, 16, "=DOUBLEIT(F5)");
        wb.set_mode(CalcMode::Automatic);
        let r = wb.full_recalc();
        rec(wb, "full", &r);
        let r = wb.set_input(CellAddr::new(s, 10, 0), "99").unwrap();
        rec(wb, "edit", &r);
        let r = wb.set_input(CellAddr::new(s, 0, 0), "5").unwrap();
        rec(wb, "edit0", &r);
        let r = wb.set_input(CellAddr::new(s, 2, 0), "-3").unwrap();
        rec(wb, "edit_vol", &r);
        let r = wb.full_recalc();
        rec(wb, "full2", &r);
        let r = wb.set_max_iterations(7);
        rec(wb, "max7", &r);
        let r = wb.set_input(CellAddr::new(s, 0, 8), "4").unwrap();
        rec(wb, "break", &r);
        let r = wb.set_input(CellAddr::new(s, 0, 8), "=H1+A2").unwrap();
        rec(wb, "close", &r);
        let r = wb.full_recalc();
        rec(wb, "full3", &r);
    }
}

struct IterRun {
    evals: Vec<usize>,
    changed: Vec<Vec<CellAddr>>,
    reports: Vec<String>,
    values: Vec<String>,
    host_log: Vec<String>,
    par_hits: u64,
}

fn run_iteration(udf_readers: bool, parallel: bool) -> IterRun {
    let mut wb = Workbook::new();
    wb.settings_edit(|e| e.options().no_iter_parallel = !parallel);
    wb.settings_edit(|e| e.options().no_mtr = true);
    wb.settings_edit(|e| e.set_threads(0));
    let host = Arc::new(Host::default());
    wb.set_function_host(Some(host.clone()));
    let (mut evals, mut changed, mut reports, mut values) =
        (Vec::new(), Vec::new(), Vec::new(), Vec::new());
    iteration_script(udf_readers)(&mut wb, &mut |wb, label, r| {
        if let Err(e) = wb.check_invariants() {
            panic!("{label} (parallel {parallel}): {e}");
        }
        evals.push(r.evaluations);
        changed.push(r.changed.clone());
        reports.push(format!(
            "{label}: circ={:?} sheets={:?}",
            r.circular, r.sheets
        ));
        values.extend(dump(wb).into_iter().map(|v| format!("{label}/{v}")));
    });
    let host_log = host.log.lock().unwrap().clone();
    IterRun {
        evals,
        changed,
        reports,
        values,
        host_log,
        par_hits: wb.book().calc.stats.par_hits,
    }
}

#[test]
fn iteration_parallel_phase() {
    let off = run_iteration(false, false);
    let on = run_iteration(false, true);
    assert_eq!(off.par_hits, 0, "no parallel phase when switched off");
    assert!(on.par_hits > 0, "the parallel phase ran with iteration on");
    assert!(
        off.reports.iter().any(|r| !r.contains("circ=None")) && off.host_log.len() > 100,
        "the script reaches the cycles and sweeps the UDF"
    );
    assert_eq!(off.reports, on.reports, "circular cell, sheets");
    assert_eq!(off.changed, on.changed, "changed lists in order");
    assert_eq!(off.values, on.values, "values");
    assert_eq!(off.host_log, on.host_log, "UDF calls in order");
    for (k, (a, b)) in off.evals.iter().zip(&on.evals).enumerate() {
        assert!(a.abs_diff(*b) <= 4, "step {k}: {a} against {b} evaluations");
    }
}

#[test]
fn iteration_parallel_phase_udf_readers() {
    let off = run_iteration(true, false);
    let on = run_iteration(true, true);
    assert!(on.par_hits > 0, "the parallel phase ran with iteration on");
    assert_eq!(off.values, on.values, "values");
    let sorted = |v: &[String]| {
        let mut v = v.to_vec();
        v.sort();
        v
    };
    assert_eq!(sorted(&off.host_log), sorted(&on.host_log), "UDF calls");
    assert_eq!(off.reports, on.reports, "circular cell, sheets");
    for (a, b) in off.changed.iter().zip(&on.changed) {
        let (mut a, mut b) = (a.clone(), b.clone());
        a.sort();
        b.sort();
        assert_eq!(a, b, "changed cells");
    }
}

#[test]
fn parallel_chain_order_reaches_host_calls() {
    same_chain("parallel_chain_order_reaches_host_calls", &|wb, rec| {
        let s = wb.model().sheet_at(0).id;
        set(wb, s, 0, 25, "1");
        set(wb, s, 1, 0, "1");

        set(wb, s, 0, 0, "=DOUBLEIT(Z1)");
        set(wb, s, 0, 1, "=A1+A2");
        set(wb, s, 0, 3, "=DOUBLEIT(Z1+1)");
        set(wb, s, 0, 2, "=B1+1");
        for r in 0..N {
            set(wb, s, r, 5, &format!("=A2+{r}"));
        }

        let r = wb.set_input(CellAddr::new(s, 1, 0), "2").unwrap();
        rec(wb, "a2", &r);

        let r = wb.set_input(CellAddr::new(s, 0, 25), "3").unwrap();
        rec(wb, "z1", &r);
    });
}

#[test]
fn parallel_chain_order_reaches_the_inert_relink() {
    same_chain(
        "parallel_chain_order_reaches_the_inert_relink",
        &|wb, rec| {
            let s = wb.model().sheet_at(0).id;
            wb.set_mode(CalcMode::Manual);
            for r in 0..N {
                set(wb, s, r, 0, &format!("{}", r % 50));
                set(wb, s, r, 1, &format!("=A{}*2", r + 1));
                set(wb, s, r, 2, &format!("=B{0}+SUM(A{0}:B{0})", r + 1));
            }
            let r = wb.full_recalc();
            rec(wb, "full", &r);
            wb.set_mode(CalcMode::Automatic);
            let r = wb.insert_rows(s, 0, 10).unwrap();
            rec(wb, "insert", &r);
        },
    );
}

fn late_script(edits: bool, name: bool) -> impl Fn(&mut Workbook, Rec) {
    move |wb: &mut Workbook, rec: Rec| {
        let s = wb.model().sheet_at(0).id;
        wb.set_mode(CalcMode::Manual);
        set(wb, s, 0, 25, "1");
        set(wb, s, 1, 0, "1");
        for r in 0..N {
            set(wb, s, r, 5, &format!("=Z1+{r}"));
        }
        set(wb, s, 1, 1, "=REFSUM(A4)");
        if name {
            wb.define_name("Three", "=Sheet1!$A$3", None).unwrap();
            set(wb, s, 2, 0, "=A2*10+Z1");
            set(wb, s, 3, 0, "=Three+1");
        } else {
            set(wb, s, 2, 0, "=A2*10+Z1");
            set(wb, s, 3, 0, "=A3+1");
        }
        let r = wb.full_recalc();
        rec(wb, "full", &r);
        if edits {
            wb.set_mode(CalcMode::Automatic);

            let r = wb.set_input(CellAddr::new(s, 0, 25), "2").unwrap();
            rec(wb, "z1", &r);
            let r = wb.full_recalc();
            rec(wb, "full2", &r);
        }
    }
}

fn late_same(name: &str, script: &Script, phase: bool) {
    let one = run(1, script, false);
    let many = run(0, script, false);
    eprintln!(
        "{name}: one {:?}, all threads {:?}, phase {}",
        one.host_log, many.host_log, many.par_hits
    );
    assert!(
        one.host_log.iter().any(|l| l.contains("Blank")),
        "{name}: the one-thread run makes the Empty call"
    );
    assert_eq!(many.par_hits > 0, phase, "{name}: the parallel phase ran");
    assert_eq!(one.values, many.values, "{name}: values");
    assert_eq!(one.host_log, many.host_log, "{name}: UDF calls in order");
}

#[test]
fn late_formulas_reach_host_calls() {
    late_same(
        "late_formulas_reach_host_calls",
        &late_script(false, false),
        true,
    );
}

#[test]
fn late_formulas_reach_host_calls_after_edits() {
    late_same(
        "late_formulas_reach_host_calls_after_edits",
        &late_script(true, false),
        true,
    );
}

#[test]
fn late_formulas_reach_host_calls_through_a_name() {
    late_same(
        "late_formulas_reach_host_calls_through_a_name",
        &late_script(true, true),
        true,
    );
}
