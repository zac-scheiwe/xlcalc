use std::sync::{Arc, Mutex};

use xlcalc::Workbook;
use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::Value;
use xlcalc_model::workbook::CalcMode;

#[derive(Default)]
struct Logger {
    log: Mutex<Vec<String>>,
}

impl xlcalc_model::workbook::HostNames for Logger {}
impl FunctionHost for Logger {
    fn signature(&self, name: &str) -> Option<Signature> {
        match name {
            "LOGIT" => Some(Signature {
                params: vec![ParamKind::Value],
                rest: ParamKind::Value,
                volatile: false,
            }),
            "REFIT" => Some(Signature {
                params: vec![ParamKind::Reference],
                rest: ParamKind::Value,
                volatile: false,
            }),
            _ => None,
        }
    }

    fn call(
        &self,
        name: &str,
        args: &[Arg],
        cx: &mut CallContext<'_>,
    ) -> Result<Value, RuntimeError> {
        let c = cx.view().caller();
        self.log
            .lock()
            .unwrap()
            .push(format!("{name}@{}:{}:{}", c.sheet.0, c.row, c.col));
        Ok(match args.first() {
            Some(Arg::Ref(areas)) => {
                let mut sum = 0.0;
                for a in areas {
                    for r in a.rect.r0..=a.rect.r1 {
                        for c in a.rect.c0..=a.rect.c1 {
                            if let Value::Number(n) = cx.view().value(CellAddr::new(a.sheet, r, c))
                            {
                                sum += n;
                            }
                        }
                    }
                }
                Value::Number(sum)
            }
            Some(Arg::Value(Value::Number(n))) => Value::Number(*n),
            _ => Value::Number(1.0),
        })
    }
}

struct Rng(u64);
impl Rng {
    fn next(&mut self, m: u32) -> u32 {
        self.0 = self
            .0
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        ((self.0 >> 33) % u64::from(m)) as u32
    }
}

const ROWS: u32 = 14;
const COLS: u32 = 5;

const SHAPES: [&str; 26] = [
    "=A1+1",
    "=B1*2+1",
    "=C1+C2",
    "=$A$1+B1",
    "=SUM(A1:B1)*2",
    "=SUM($C$1:$C$3)",
    "=LOGIT(A1)",
    "=REFIT(A1:A3)+1",
    "=SEQUENCE(2)",
    "=A1:A2*2",
    "=nm+1",
    "=nm*B1",
    "=Sheet2!A1*2",
    "=Sheet2!B2+A1",
    "=IF(A1>2,B1,C1)",
    "=SUM(C:C)",
    "=XLOOKUP(1,A1:A3,B1:B3)",
    "=CONCAT(A1,B1)",
    "=LET(x,A1,x+1)",
    "=A1 B1:B2",
    "=A1:B1",
    "=SUMIF(A1:A3,\">1\",B1)",
    "=ROW()+D1",
    "=INDIRECT(\"C1\")+1",
    "5",
    "=E1+1",
];

const HIDDEN: [&str; 5] = [
    "_xlfn.XLOOKUP",
    "_xlfn.CONCAT",
    "_xlfn.LET",
    "_xlpm.x",
    "_xlfn.SEQUENCE",
];

struct Side {
    wb: Workbook,
    host: Arc<Logger>,
    s: [xlcalc_core::address::SheetId; 2],
}

impl Side {
    fn new(fast: bool, manual: bool, threads: bool) -> Side {
        let mut wb = Workbook::new();
        let host = Arc::new(Logger::default());
        wb.set_function_host(Some(host.clone()));
        wb.settings_edit(|e| e.options().no_fast_write = !fast);
        let s2 = wb.add_sheet("Sheet2").unwrap();
        let s = [wb.model().sheet_at(0).id, s2];
        wb.settings_edit(|e| e.set_multi_threaded(threads));
        wb.set_mode(if manual {
            CalcMode::Manual
        } else {
            CalcMode::Automatic
        });
        Side { wb, host, s }
    }

    fn observe(&mut self, what: &str, extra: &str) -> String {
        let mut out = format!("{what}\n{extra}\n");
        out += &std::mem::take(&mut *self.host.log.lock().unwrap()).join(",");
        out += "\n";
        out += &self.wb.debug_chain_keys();
        out += "\n";
        out += &self.wb.debug_formula_state();
        for &s in &self.s {
            for r in 0..ROWS + 6 {
                for c in 0..COLS + 2 {
                    out += &format!("{:?}|", self.wb.book().value(CellAddr::new(s, r, c)));
                }
            }
        }
        for h in HIDDEN {
            out += &format!("{h}={} ", self.wb.model().names().has_hidden(h));
        }
        out += &format!("\n{:?}", self.wb.notices());
        out
    }
}

fn scenario(seed: u64) {
    let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x103);
    let manual = g.next(3) == 0;
    let threads = g.next(2) == 0;
    let mut sides = [
        Side::new(true, manual, threads),
        Side::new(false, manual, threads),
    ];
    let steps = 8 + g.next(12);
    for step in 0..steps {
        let sheet = g.next(2) as usize;
        let r0 = g.next(ROWS - 6);
        let c0 = g.next(COLS - 2);
        let rows = 1 + g.next(6);
        let cols = 1 + g.next(3);
        let rect = Rect::new(r0, c0, r0 + rows - 1, c0 + cols - 1);
        let shape = SHAPES[g.next(SHAPES.len() as u32) as usize];
        let kind = g.next(18);
        let down = g.next(2) == 0;
        let at = (g.next(ROWS), g.next(COLS));
        let num = g.next(9);
        let other = g.next(2) as usize;
        let mut seen: Vec<String> = Vec::new();
        for side in &mut sides {
            let s = side.s[sheet];
            let addr = CellAddr::new(s, at.0, at.1);
            let first = CellAddr::new(s, rect.r0, rect.c0);
            let src = if down {
                Rect::new(rect.r0, rect.c0, rect.r0, rect.c1)
            } else {
                Rect::new(rect.r0, rect.c0, rect.r1, rect.c0)
            };
            let what;
            let extra;
            match kind {
                0..=2 => {
                    what = format!("fill {shape} {src:?} -> {rect:?}");
                    let a = side.wb.set_input(first, shape).map(|r| r.evaluations);
                    let b = side.wb.copy_range(s, Rect::cell(rect.r0, rect.c0), first);
                    let c = side.wb.fill(s, src, rect);
                    extra = format!("{a:?} {b:?} {c:?}");
                }
                3 | 4 => {
                    what = format!("autofill {shape} {src:?} -> {rect:?}");
                    let a = side.wb.set_input(first, shape).map(|r| r.evaluations);
                    let b =
                        side.wb
                            .autofill(s, src, rect, xlcalc_model::fillbase::FillType::Default);
                    extra = format!("{a:?} {b:?}");
                }
                5 => {
                    what = format!("copy {rect:?} -> {addr:?}");
                    extra = format!("{:?}", side.wb.copy_range(s, rect, addr));
                }
                6 => {
                    what = format!("paste {rect:?} -> {addr:?} sheet {other}");
                    let to = side.s[other];
                    let dst = Rect::new(at.0, at.1, at.0 + rows - 1, at.1 + cols - 1);
                    let spec = xlcalc_model::pastespecial::PasteSpecial {
                        what: if num.is_multiple_of(2) {
                            xlcalc_model::pastespecial::PasteWhat::Formulas
                        } else {
                            xlcalc_model::pastespecial::PasteWhat::All
                        },
                        ..Default::default()
                    };
                    extra = format!("{:?}", side.wb.paste_special(s, rect, to, dst, &spec));
                }
                7 | 8 => {
                    what = format!("single {shape} {addr:?}");
                    extra = format!(
                        "{:?}",
                        side.wb.set_input(addr, shape).map(|r| r.evaluations)
                    );
                }
                9 => {
                    what = format!("run {rect:?}");
                    let mut out = Vec::new();
                    for row in rect.r0..=rect.r1 {
                        let a = CellAddr::new(s, row, rect.c0);
                        let t = format!("={}{}+1", (b'A' + rect.c0 as u8) as char, row.max(1));
                        out.push(format!(
                            "{:?}",
                            side.wb.set_input(a, &t).map(|r| r.evaluations)
                        ));
                    }
                    extra = out.join(";");
                }
                10 => {
                    what = format!("scoped {shape} {rect:?}");
                    let r = side.wb.with_range_entry(|wb| {
                        wb.creating_formulas(|wb| {
                            let mut out = vec![format!(
                                "{:?}",
                                wb.set_input(first, shape).map(|r| r.evaluations)
                            )];
                            for row in rect.r0..=rect.r1 {
                                for col in rect.c0..=rect.c1 {
                                    let a = CellAddr::new(s, row, col);
                                    if a != first {
                                        out.push(format!(
                                            "{:?}",
                                            wb.copy_range(s, Rect::cell(rect.r0, rect.c0), a)
                                                .map(|r| (r.evaluations, r.changed))
                                        ));
                                    }
                                }
                            }
                            out
                        })
                    });
                    extra = r.join(";");
                }
                11 => {
                    what = format!("value {addr:?} {num}");
                    extra = format!("{:?}", side.wb.set_value(addr, Value::Number(num as f64)));
                }
                12 => {
                    what = format!("clear {rect:?}");
                    extra = format!("{:?}", side.wb.clear_range(s, rect));
                }
                13 => {
                    what = "recalc".into();
                    extra = format!("{:?}", side.wb.recalc());
                }
                14 => {
                    what = format!("name {num}");
                    let to = if num.is_multiple_of(2) {
                        "=Sheet1!$C$1".to_string()
                    } else {
                        format!("={num}")
                    };
                    extra = format!("{:?}", side.wb.define_name("nm", &to, None));
                }
                15 => {
                    what = format!("cut {rect:?} -> {addr:?}");
                    extra = format!("{:?}", side.wb.move_range(s, rect, addr));
                }
                16 => {
                    what = format!("formula {shape} {addr:?}");
                    extra = format!("{:?}", side.wb.set_formula(addr, shape));
                }
                _ => {
                    let m = num.is_multiple_of(2);
                    what = format!("mode {m}");
                    extra = format!(
                        "{:?}",
                        side.wb.set_mode(if m {
                            CalcMode::Manual
                        } else {
                            CalcMode::Automatic
                        })
                    );
                }
            }
            if std::env::var_os("WRITE_TRACE").is_some() {
                eprintln!("step {step}: {what}");
            }
            seen.push(side.observe(&what, &extra));
        }
        if seen[0] != seen[1] {
            let diff: Vec<String> = seen[0]
                .lines()
                .zip(seen[1].lines())
                .filter(|(p, q)| p != q)
                .map(|(p, q)| format!("fast:    {p}\ngeneral: {q}"))
                .collect();
            panic!("differs, seed {seed} step {step}\n{}", diff.join("\n"));
        }
    }
}

#[test]
fn the_formula_write_shortcuts_match_the_general_route() {
    let seeds: u64 = std::env::var("WRITE_SEEDS")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(150);
    let from: u64 = std::env::var("WRITE_FROM")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(0);
    for seed in from..seeds {
        scenario(seed);
    }
}
