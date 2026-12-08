use std::sync::{Arc, Mutex};

use xlcalc::Workbook;
use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::pastespecial::{PasteSpecial, PasteWhat};
use xlcalc_model::workbook::CalcMode;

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
        let v = match args.first() {
            Some(Arg::Value(Value::Number(n))) => *n,
            Some(Arg::Value(Value::Blank)) => 0.0,
            _ => return Err(RuntimeError),
        };
        self.log.lock().unwrap().push(format!("{name} {v}"));
        Ok(Value::Number(v * 2.0))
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
            let a = CellAddr::new(s, r, c);
            match wb.book().value(a) {
                Value::Number(n) => out.push_str(&format!("{:016x} ", n.to_bits())),
                v => out.push_str(&format!("{v:?} ")),
            }
            if let Some(t) = wb.book().formula_text(a) {
                out.push_str(&format!("[{t}] "));
            }
        }
        out.push('\n');
    }
    out
}

const COLS: u32 = 12;

fn cell_text(g: &mut Rng, r: u32, c: u32, spills: bool) -> Option<String> {
    let row = r + 1;
    let col = |k: u32| char::from(b'A' + k as u8);
    if c == 0 {
        return (g.next(4) > 0).then(|| format!("{}", g.next(100)));
    }
    let left = col(c - 1);
    Some(match g.next(22) {
        0..=4 => return None,
        5 => format!("=DOUBLEIT({left}{row})"),
        6 => format!("=RAND()*0+{left}{row}"),
        7 => format!("=Big+{left}{row}"),
        8 if spills => "=SEQUENCE(2,1)".to_string(),
        8 => format!("=DOUBLEIT({left}{row})+1"),
        9 => format!("=SUM(A{row}:{left}{})", row + 2),
        10 => format!("=Data!A{}+1", 1 + g.next(40)),
        11 => format!("=1/3+{left}{row}"),
        12 => format!("=IF({left}{row}>50,\"t{row}\",{left}{row})"),
        13 => format!("=1/0*{left}{row}"),
        14..=15 => format!("={left}{row}*2"),
        16 => format!("t{}", g.next(100)),
        _ => format!("{}", g.next(100)),
    })
}

fn put(wb: &mut Workbook, a: CellAddr, t: &str) -> String {
    if t.starts_with('=') {
        format!("{:?}", wb.set_formula(a, t))
    } else if let Ok(n) = t.parse::<f64>() {
        format!("{:?}", wb.set_value(a, Value::Number(n)))
    } else {
        format!("{:?}", wb.set_value(a, Value::from(t)))
    }
}

fn script(
    seed: u64,
    reference: bool,
    mode: CalcMode,
    spills: bool,
) -> (Vec<String>, Vec<String>, (u64, u64)) {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0x9a57);
    let mut wb = Workbook::new();
    wb.edit_options_mut().no_bulk_paste = reference;
    wb.seed_random(seed + 11);
    let host = Arc::new(Host::default());
    wb.set_function_host(Some(host.clone()));
    wb.set_mode(CalcMode::Manual);
    let s = wb.model().sheet_at(0).id;
    let sname = wb.model().sheet_at(0).name.clone();
    let d = wb.add_sheet("Data").unwrap();
    wb.define_name("Big", "=Data!$B$1*3", None).unwrap();
    wb.set_value(CellAddr::new(d, 0, 1), Value::Number(5.0));
    let rows = 120 + g.next(120);
    for r in 0..rows {
        for c in 0..COLS {
            if let Some(t) = cell_text(&mut g, r, c, spills) {
                let _ = put(&mut wb, CellAddr::new(s, r, c), &t);
            }
        }
    }
    if g.next(2) == 0 {
        wb.set_number_format(s, Rect::new(0, 0, rows, COLS), "0.0");
        wb.set_precision_as_displayed(true);
    }

    for r in 0..40 {
        let a = 1 + g.next(rows);
        let f = match g.next(6) {
            0 => format!("={sname}!G{a}+{sname}!H{a}"),
            1 => format!("=SUM({sname}!F{a}:J{})/7", a + 5),
            2 => format!("=RAND()*0+{sname}!I{a}"),
            3 => format!("=DOUBLEIT({sname}!J{a})"),
            4 => format!("=COUNT({sname}!K:K)"),
            _ => format!("=IFERROR({sname}!L{a}*2,-1)"),
        };
        wb.set_formula(CellAddr::new(d, r, 2), &f).unwrap();
        let k = 1 + g.next(rows);
        let f = match g.next(4) {
            0 => format!("=G{k}+L{k}"),
            1 => format!("=SUM(F{k}:K{})", k + 3),
            2 if r > 0 => format!("=N{r}+H{k}"),
            _ => format!("=DOUBLEIT(I{k})+RAND()*0"),
        };
        wb.set_formula(CellAddr::new(s, r, 13), &f).unwrap();
    }
    let mut trace = Vec::new();
    let note = |wb: &mut Workbook, trace: &mut Vec<String>, what: &str, r: String| {
        let notices = wb.take_notices();
        let st = &wb.book().calc.state;
        let state = wb.debug_formula_state();
        if mode == CalcMode::Manual {
            let live = |f: &u32| {
                wb.model()
                    .formulas
                    .get(*f as usize)
                    .is_some_and(|x| x.is_some())
            };
            let set = |v: &[u32], dirty: bool| {
                let mut v: Vec<u32> = v
                    .iter()
                    .copied()
                    .filter(|f| live(f) && (!dirty || wb.model().hot(*f).dirty))
                    .collect();
                v.sort_unstable();
                v.dedup();
                v
            };
            trace.push(format!(
                "{what}: {r} dirty={:?} entered={:?} pending={:?} notices={notices:?}",
                set(&st.dirty_list, true),
                set(&st.entered, false),
                xlcalc_calc::calc::pending_formulas(wb.book())
            ));

            let (head, rest) = state.split_once('\n').unwrap();
            let pass = &head[..head.find(" entered=").unwrap()];
            let sbr = &head[head.find(" sbr=").unwrap()..];
            trace.push(format!("{pass}{sbr}\n{rest}"));
        } else {
            trace.push(format!(
                "{what}: {r} dirty={:?} entered={:?} pending={:?} notices={notices:?}",
                st.dirty_list,
                st.entered,
                xlcalc_calc::calc::pending_formulas(wb.book())
            ));
            trace.push(state);
        }
        trace.push(wb.debug_chain_keys());
        trace.push(dump(wb, s, rows + 4, 14));
        trace.push(dump(wb, d, 42, 3));
    };
    wb.set_mode(mode);
    let r = wb.full_recalc();
    note(&mut wb, &mut trace, "full", format!("{r:?}"));
    for step in 0..5 {
        let h = 60 + g.next(rows / 2);
        let w = 2 + g.next(4);
        let src = Rect::new(g.next(rows / 3), g.next(4), 0, 0);
        let src = Rect::new(src.r0, src.c0, src.r0 + h - 1, src.c0 + w - 1);
        let (dr, dc) = (g.next(rows / 2), 4 + g.next(4));
        let dst = match g.next(4) {
            0 => Rect::new(dr, dc, dr + 2 * h - 1, dc + w - 1),
            _ => Rect::new(dr, dc, dr, dc),
        };
        let spec = PasteSpecial {
            what: PasteWhat::Values,
            skip_blanks: g.next(4) == 0,
            ..PasteSpecial::default()
        };
        let ss = if g.next(5) == 0 { d } else { s };
        let r = wb.paste_special(ss, src, s, dst, &spec);
        note(
            &mut wb,
            &mut trace,
            &format!("paste {step} {src:?} -> {dst:?} {}", spec.skip_blanks),
            format!("{r:?}"),
        );
        if mode == CalcMode::Manual && step % 2 == 1 {
            let r = wb.recalc();
            note(
                &mut wb,
                &mut trace,
                &format!("calc after paste {step}"),
                format!("{r:?}"),
            );
        }
        for _ in 0..20 {
            let (r, c) = (g.next(rows), g.next(COLS));
            if let Some(t) = cell_text(&mut g, r, c, spills) {
                let res = put(&mut wb, CellAddr::new(s, r, c), &t);
                note(&mut wb, &mut trace, &format!("enter {step}"), res);
            }
        }
        let r = wb.set_value(CellAddr::new(d, 0, 1), Value::Number(g.next(9) as f64));
        note(
            &mut wb,
            &mut trace,
            &format!("input {step}"),
            format!("{r:?}"),
        );
        if mode == CalcMode::Manual && step % 2 == 0 {
            let r = wb.recalc();
            note(
                &mut wb,
                &mut trace,
                &format!("recalc {step}"),
                format!("{r:?}"),
            );
        }
    }
    let log = host.log.lock().unwrap().clone();
    let st = wb.edit_stats();
    (trace, log, (st.bulk_pastes, st.bulk_paste_rects))
}

fn compare(seed: u64, mode: CalcMode, spills: bool) -> (u64, u64) {
    let (t_old, l_old, n_old) = script(seed, true, mode, spills);
    let (t_new, l_new, n_new) = script(seed, false, mode, spills);
    assert_eq!(
        n_old,
        (0, 0),
        "seed {seed}: the reference arm took the bulk path"
    );
    assert_eq!(l_old, l_new, "host calls, seed {seed} {mode:?}");
    assert_eq!(t_old.len(), t_new.len());
    for (i, (a, b)) in t_old.iter().zip(&t_new).enumerate() {
        if a != b {
            let at = a
                .bytes()
                .zip(b.bytes())
                .position(|(x, y)| x != y)
                .unwrap_or(0);
            let w = |s: &str| {
                let lo = s.floor_char_boundary(at.saturating_sub(80));
                let hi = s.floor_char_boundary((at + 120).min(s.len()));
                s[lo..hi].to_string()
            };
            panic!(
                "seed {seed} {mode:?}: trace entry {i} differs at byte {at}\nold: {}\nnew: {}",
                w(a),
                w(b)
            );
        }
    }
    n_new
}

fn run(mode: CalcMode, seeds: std::ops::Range<u64>) {
    let (mut bulk, mut rects) = (0, 0);
    for seed in seeds {
        for spills in [true, false] {
            let (b, r) = compare(seed, mode, spills);
            bulk += b;
            rects += r;
        }
    }

    assert!(
        rects > 0 && bulk > rects,
        "bulk {bulk}, whole rectangles {rects}"
    );
}

#[test]
fn bulk_paste_matches_cell_by_cell_automatic() {
    run(CalcMode::Automatic, 0..6);
}

#[test]
fn bulk_paste_matches_cell_by_cell_manual() {
    run(CalcMode::Manual, 20..26);
}

#[test]
fn bulk_paste_precision_as_displayed() {
    let mut got = Vec::new();
    for reference in [true, false] {
        let mut wb = Workbook::new();
        wb.edit_options_mut().no_bulk_paste = reference;
        let s = wb.model().sheet_at(0).id;
        for r in 0..600 {
            wb.set_formula(CellAddr::new(s, r, 0), &format!("={r}/7"))
                .unwrap();
            wb.set_value(CellAddr::new(s, r, 1), Value::Number(r as f64 / 7.0));
        }
        wb.set_formula(CellAddr::new(s, 0, 5), "=SUM(C1:D600)")
            .unwrap();
        wb.set_number_format(s, Rect::new(0, 2, 700, 3), "0.0");
        wb.set_precision_as_displayed(true);
        let spec = PasteSpecial {
            what: PasteWhat::Values,
            ..PasteSpecial::default()
        };
        wb.paste_special(s, Rect::new(0, 0, 599, 1), s, Rect::new(0, 2, 0, 2), &spec)
            .unwrap();
        let v = |r, c| wb.book().value(CellAddr::new(s, r, c));
        got.push(format!("{:?} {:?} {:?}", v(3, 2), v(3, 3), v(0, 5)));
        assert_eq!(wb.edit_stats().bulk_pastes, u64::from(!reference));
    }
    assert_eq!(got[0], got[1]);

    assert!(
        got[0].starts_with("Number(0.4) Number(0.42857"),
        "{}",
        got[0]
    );
}
