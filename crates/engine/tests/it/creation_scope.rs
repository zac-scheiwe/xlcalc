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
            "VOLIT" => Some(Signature {
                params: vec![],
                rest: ParamKind::Value,
                volatile: true,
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

const ROWS: u32 = 16;
const COLS: u32 = 5;

const SHAPES: [&str; 24] = [
    "=SUM(A1:B1)*2",
    "=A1+1",
    "=C1+1",
    "=C2+1",
    "=C1+C2",
    "=B1+C3",
    "=LOGIT(1)+A1",
    "=LOGIT(A1)",
    "=REFIT(A1:A3)",
    "=REFIT(C1:C3)+1",
    "=VOLIT()",
    "=VOLIT()+C1",
    "=INDIRECT(\"C1\")+1",
    "=SEQUENCE(2)",
    "=A1:A2*2",
    "=SUM(C:C)",
    "=SUM($C$1:$C$3)",
    "=IF(A1>2,B1,C1)",
    "=Sheet2!A1*2",
    "=D1*2",
    "=SUM(A1:E1)",
    "5",
    "=ROW()",
    "=COUNT(C1:C9)",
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
        wb.settings_edit(|e| e.options().no_fast_creation = !fast);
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
        for &s in &self.s {
            for r in 0..ROWS + 10 {
                for c in 0..COLS + 2 {
                    out += &format!("{:?}|", self.wb.book().value(CellAddr::new(s, r, c)));
                }
            }
        }
        out += &format!("\n{:?}", self.wb.notices());
        out
    }
}

fn scenario(seed: u64) {
    let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0xc0de);
    let manual = g.next(3) == 0;
    let threads = g.next(2) == 0;
    let mut sides = [
        Side::new(true, manual, threads),
        Side::new(false, manual, threads),
    ];
    let steps = 8 + g.next(10);
    for step in 0..steps {
        let sheet = g.next(2) as usize;
        let r0 = g.next(ROWS - 8);
        let c0 = g.next(COLS - 2);
        let rows = 1 + g.next(8);
        let cols = 1 + g.next(3);
        let rect = Rect::new(r0, c0, r0 + rows - 1, c0 + cols - 1);

        let shift = g.next(3);
        let rect2 = if g.next(3) == 0 {
            Rect::new(rect.r0 + shift, rect.c0, rect.r1 + shift, rect.c1)
        } else {
            rect
        };
        let areas = [rect, rect2];
        let shape = SHAPES[g.next(SHAPES.len() as u32) as usize];
        let legacy = g.next(2) == 0;
        let kind = g.next(14);
        let items: Vec<&str> = (0..rows * cols)
            .map(|_| SHAPES[g.next(SHAPES.len() as u32) as usize])
            .collect();
        let at = (g.next(ROWS), g.next(COLS));
        let num = g.next(9);
        let mode = g.next(2) == 0;
        let mut seen: Vec<String> = Vec::new();
        for side in &mut sides {
            let s = side.s[sheet];
            let addr = CellAddr::new(s, at.0, at.1);
            let extra;
            let what;
            match kind {
                0..=6 => {
                    what = format!("scalar {shape} {rect:?} {rect2:?} legacy={legacy}");
                    let first = CellAddr::new(s, rect.r0, rect.c0);
                    let r = side.wb.with_range_entry(|wb| {
                        wb.creating_formulas(|wb| {
                            let mut out = Vec::new();
                            let put = |wb: &mut Workbook, a: CellAddr| {
                                if legacy {
                                    wb.set_legacy_input(a, shape)
                                } else {
                                    wb.set_input(a, shape)
                                }
                            };
                            out.push(format!("{:?}", put(wb, first).map(|r| r.evaluations)));
                            let src = Rect::cell(first.row, first.col);
                            if shape.starts_with('=') {
                                for area in areas {
                                    for row in area.r0..=area.r1 {
                                        for col in area.c0..=area.c1 {
                                            let a = CellAddr::new(s, row, col);
                                            if a == first {
                                                continue;
                                            }
                                            let r = wb.copy_range(s, src, a);
                                            out.push(format!(
                                                "{:?}",
                                                r.map(|r| (r.evaluations, r.changed))
                                            ));
                                        }
                                    }
                                }
                            } else {
                                for area in areas {
                                    for row in area.r0..=area.r1 {
                                        for col in area.c0..=area.c1 {
                                            let a = CellAddr::new(s, row, col);
                                            if a != first {
                                                out.push(format!(
                                                    "{:?}",
                                                    put(wb, a).map(|r| r.evaluations)
                                                ));
                                            }
                                        }
                                    }
                                }
                            }
                            out
                        })
                    });
                    extra = r.join(";");
                }
                7 | 8 => {
                    what = format!("distinct {rect:?} legacy={legacy}");
                    let r = side.wb.with_range_entry(|wb| {
                        wb.creating_formulas(|wb| {
                            wb.bulk_entry(|wb| {
                                let mut out = Vec::new();
                                for (i, row) in (rect.r0..=rect.r1).enumerate() {
                                    for (j, col) in (rect.c0..=rect.c1).enumerate() {
                                        let t = items[i * cols as usize + j];
                                        let a = CellAddr::new(s, row, col);
                                        let r = if legacy {
                                            wb.set_legacy_input(a, t)
                                        } else {
                                            wb.set_input(a, t)
                                        };
                                        out.push(format!("{:?}", r.map(|r| r.evaluations)));
                                    }
                                }
                                out
                            })
                        })
                    });
                    extra = r.join(";");
                }
                9 => {
                    what = format!("single {shape} {addr:?}");
                    extra = format!(
                        "{:?}",
                        side.wb.set_input(addr, shape).map(|r| r.evaluations)
                    );
                }
                10 => {
                    what = format!("value {addr:?} {num}");
                    extra = format!("{:?}", side.wb.set_value(addr, Value::Number(num as f64)));
                }
                11 => {
                    what = format!("clear {addr:?}");
                    extra = format!("{:?}", side.wb.clear(addr));
                }
                12 => {
                    what = "recalc".into();
                    extra = format!("{:?}", side.wb.recalc());
                }
                _ => {
                    what = format!("mode {mode}");
                    extra = format!(
                        "{:?}",
                        side.wb.set_mode(if mode {
                            CalcMode::Manual
                        } else {
                            CalcMode::Automatic
                        })
                    );
                }
            }
            if std::env::var_os("CREATION_TRACE").is_some() {
                eprintln!("step {step}: {what}");
            }
            seen.push(side.observe(&what, &extra));
        }
        if seen[0] != seen[1] {
            let (x, y) = (seen[0].lines(), seen[1].lines());
            let diff: Vec<String> = x
                .zip(y)
                .filter(|(p, q)| p != q)
                .map(|(p, q)| {
                    format!(
                        "fast:  {p}
laid:  {q}"
                    )
                })
                .collect();
            panic!(
                "differs, seed {seed} step {step}
{}",
                diff.join(
                    "
"
                )
            );
        }
    }
}

#[test]
fn the_scope_block_in_entry_order_matches_laying_it_out_at_every_recalculation() {
    let seeds: u64 = std::env::var("CREATION_SEEDS")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(400);
    let from: u64 = std::env::var("CREATION_FROM")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(0);
    for seed in from..seeds {
        scenario(seed);
    }
}
