use std::sync::{Arc, Mutex};

use xlcalc::edit::{sort::SortKey, sort::SortSpec};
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

const ROWS: u32 = 14;
const COLS: u32 = 4;

const SHAPES: [&str; 15] = [
    "=A{r}*2",
    "=SUM(A{r}:B{r})",
    "=A{p}+1",
    "=A{n}+B{r}",
    "=$A$1+A{r}",
    "=A{r}&\"x\"",
    "=Sheet2!A{r}+1",
    "=LOGIT(A{r})",
    "=REFIT(A{r}:B{r})",
    "=VOLIT()+A{r}",
    "=IF(A{r}>3,B{r},C{r})",
    "=ROW()",
    "=SUM(A:A)",
    "=C{p}+1",
    "=INDIRECT(\"A\"&ROW())",
];

const TEXTS: [&str; 12] = [
    "apple",
    "Apple",
    "APPLE",
    "banana",
    "Bananas",
    "cherry",
    "\u{e9}clair",
    "eclair",
    "zed",
    "Zed",
    "k1",
    "k10",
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
        wb.settings_edit(|e| e.options().no_fast_sort = !fast);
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
            for r in 0..ROWS + 3 {
                for c in 0..COLS + 1 {
                    let a = CellAddr::new(s, r, c);
                    out += &format!(
                        "{:?}~{:?}~{:?}|",
                        self.wb.book().value(a),
                        self.wb.book().formula_text(a),
                        self.wb.book().formula_text_r1c1(a)
                    );
                }
            }
        }
        out += &format!("\n{:?}", self.wb.notices());
        out
    }
}

fn scenario(seed: u64) -> usize {
    let mut ok = 0;
    let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x50a7);
    let manual = g.next(3) == 0;
    let threads = g.next(2) == 0;
    let mut sides = [
        Side::new(true, manual, threads),
        Side::new(false, manual, threads),
    ];

    let text_keys = g.next(2) == 0;
    let mut cells: Vec<(u32, u32, String)> = Vec::new();
    for r in 0..ROWS {
        let a = if text_keys {
            TEXTS[g.next(TEXTS.len() as u32) as usize].to_string()
        } else {
            g.next(6).to_string()
        };
        cells.push((r, 0, a));
        match g.next(6) {
            0 => {}
            1 => cells.push((r, 1, "=1/0".to_string())),
            2 => cells.push((r, 1, TEXTS[g.next(TEXTS.len() as u32) as usize].to_string())),
            _ => cells.push((r, 1, g.next(4).to_string())),
        }
        for c in 2..COLS {
            if g.next(4) == 0 {
                cells.push((r, c, g.next(9).to_string()));
            } else {
                let shape = SHAPES[g.next(SHAPES.len() as u32) as usize];
                let f = shape
                    .replace("{r}", &(r + 1).to_string())
                    .replace("{p}", &r.max(1).to_string())
                    .replace("{n}", &(r + 2).to_string());
                cells.push((r, c, f));
            }
        }
    }
    for side in &mut sides {
        for (i, &s) in side.s.iter().enumerate() {
            for (r, c, t) in &cells {
                let t = if i == 1 && t.starts_with('=') {
                    "7"
                } else {
                    t.as_str()
                };
                let a = CellAddr::new(s, *r, *c);
                if t.starts_with('=') || t.parse::<f64>().is_ok() {
                    let _ = side.wb.set_formula(a, t);
                } else {
                    side.wb.set_value(a, Value::from(t));
                }
            }
        }
        side.wb.full_recalc();
        side.host.log.lock().unwrap().clear();
    }
    for step in 0..(2 + g.next(3)) {
        let r0 = g.next(4);
        let r1 = ROWS - 1 - g.next(3);
        let c1 = 1 + g.next(COLS - 1);
        let rect = Rect::new(r0, 0, r1, c1);
        let nkeys = 1 + g.next(2);
        let keys: Vec<SortKey> = (0..nkeys)
            .map(|_| SortKey {
                index: g.next(c1 + 1),
                descending: g.next(2) == 0,
                color: None,
            })
            .collect();
        let spec = SortSpec {
            keys,
            header: g.next(3) == 0,
            by_columns: false,
            match_case: g.next(4) == 0,
            ..Default::default()
        };
        let sheet = g.next(2) as usize;
        let mut seen: Vec<String> = Vec::new();
        for side in &mut sides {
            let r = xlcalc::edit::sort::sort_range(&mut side.wb, side.s[sheet], rect, &spec);
            ok += usize::from(r.is_ok());
            let extra = format!("{r:?}");
            seen.push(side.observe(&format!("step {step} {rect:?} {spec:?}"), &extra));
        }
        assert_eq!(seen[0], seen[1], "seed {seed} step {step}");
    }
    ok
}

#[test]
fn sort_fast_path_equals_old_path() {
    let ok: usize = (0..3000).map(scenario).sum();

    assert!(ok > 6000, "{ok} sorts accepted");
}
