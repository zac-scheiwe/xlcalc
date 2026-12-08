use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::CalcMode;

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

const ROWS: u32 = 40;
const COLS: u32 = 10;

fn dump(wb: &Workbook) -> String {
    let mut out = String::new();
    let ids: Vec<(SheetId, String)> = wb
        .model()
        .sheets
        .iter()
        .map(|s| (s.id, s.name.clone()))
        .collect();
    for (s, name) in ids {
        out.push_str(&format!("[{name}]\n"));
        for r in 0..ROWS {
            for c in 0..COLS {
                let a = CellAddr::new(s, r, c);
                match wb.book().value(a) {
                    Value::Number(n) => out.push_str(&format!("{:016x}", n.to_bits())),
                    v => out.push_str(&format!("{v:?}")),
                }
                if let Some(t) = wb.book().formula_text(a) {
                    out.push_str(&format!(" {t}"));
                }
                out.push_str(" | ");
            }
            out.push('\n');
        }
        for (r, c) in [
            (1, 0),
            (2, 1),
            (5, 0),
            (9, 2),
            (12, 1),
            (0, 0),
            (20, 0),
            (3, 7),
        ] {
            out.push_str(&format!(
                "deps {r},{c}: {:?}\n",
                wb.dependents(CellAddr::new(s, r, c))
            ));
        }
    }
    out
}

fn formula_state(wb: &Workbook) -> String {
    use std::hash::{Hash, Hasher};
    let mut ids = wb.model().formula_ids();
    let mut out = String::new();
    for line in wb.debug_formula_state().lines() {
        let Some(at) = line.find(" tree=") else {
            out.push_str(line);
            out.push('\n');
            continue;
        };
        let fid = ids.next().expect("one line per formula");
        let mut h = std::collections::hash_map::DefaultHasher::new();
        format!("{:?}", wb.model().formula(fid).formula.root).hash(&mut h);
        let rest = &line[at + 6..];
        let rest = rest.trim_start_matches(|c: char| c.is_ascii_digit());
        out.push_str(&format!("{} tree={:016x}{rest}\n", &line[..at], h.finish()));
    }
    assert!(ids.next().is_none(), "one line per formula");
    out
}

fn build(g: &mut Rng, reference: bool, mode: CalcMode) -> (Workbook, SheetId, SheetId) {
    let mut wb = Workbook::new();
    wb.edit_options_mut().no_retained_relink = reference;
    wb.edit_options_mut().no_copy_share = reference;
    wb.set_mode(CalcMode::Manual);
    let s = wb.model().sheet_at(0).id;
    let d = wb.add_sheet("Data").unwrap();
    let n = 6 + g.next(8);
    for (c, h) in ["a", "b", "c", "d"].iter().enumerate() {
        wb.set_input(CellAddr::new(s, 0, c as u32), h).unwrap();
    }
    for r in 1..=n {
        wb.set_value(CellAddr::new(s, r, 0), Value::Number(g.next(50) as f64));
        wb.set_value(CellAddr::new(s, r, 1), Value::Number(g.next(50) as f64));
        wb.set_formula(CellAddr::new(s, r, 3), &format!("=A{}+B{}", r + 1, r + 1))
            .unwrap();
    }
    wb.add_table("Sales", s, Rect::new(0, 0, n, 3)).unwrap();

    let _ = wb.set_formula(CellAddr::new(s, 1, 2), "=[@a]*2+Sales[[#This Row],[b]]");
    wb.define_name("ColA", "=Sales[a]", None).unwrap();
    wb.define_name("Whole", "=Sales", None).unwrap();
    wb.define_name("Plain", "=Sheet1!$B$2:$B$5", None).unwrap();
    let last = n + 1;
    let readers = [
        "=SUM(Sales[a])".to_string(),
        "=COUNTA(Sales[#All])".to_string(),
        "=SUM(ColA)+ROWS(Whole)".to_string(),
        format!("=SUM(A2:A{last})"),
        format!("=SUM($B$2:$B${last})*2"),
        format!("=SUM(A1:D{last})"),
        "=A3*2".to_string(),
        "=SUM(Plain)".to_string(),
        "=Sales[[#Headers],[b]]".to_string(),
        "=SEQUENCE(2,1,F1)".to_string(),
        "=SUM(Sheet1:Data!A2)".to_string(),
        "=RAND()*0+B4".to_string(),
        "=Data!A1+1".to_string(),
        "=INDEX(Sales[d],2)".to_string(),
    ];
    for (i, f) in readers.iter().enumerate() {
        let (r, c) = (20 + i as u32 % 12, 5 + i as u32 / 12);
        let _ = wb.set_formula(CellAddr::new(s, r, c), f);
    }

    for r in 1..=n.min(5) {
        let _ = wb.set_formula(CellAddr::new(s, r, 6), "=Sales[@a]+1");
    }
    wb.set_value(CellAddr::new(d, 0, 0), Value::Number(3.0));
    for r in 1..12 {
        let f = match g.next(6) {
            0 => format!("=Sheet1!A{}*2", 1 + g.next(ROWS)),
            1 => "=SUM(Sales[b])".to_string(),
            2 => format!("=SUM(Sheet1!A2:A{last})"),
            3 => format!("=Sheet1!D{}+A{r}", 2 + g.next(n)),
            4 => "=SUM(Sheet1!F20:F25)".to_string(),
            _ => format!("=A{r}+1"),
        };
        let _ = wb.set_formula(CellAddr::new(d, r, 0), &f);
        wb.set_value(CellAddr::new(d, r, 1), Value::Number(g.next(20) as f64));
    }
    wb.set_mode(mode);
    (wb, s, d)
}

fn script(seed: u64, reference: bool, mode: CalcMode) -> (Vec<String>, u64, Done) {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0x7ab1);
    let (mut wb, s, d) = build(&mut g, reference, mode);
    wb.seed_random(seed + 3);
    let mut trace = Vec::new();
    let note = |wb: &mut Workbook, trace: &mut Vec<String>, what: &str, r: String| {
        let notices = wb.take_notices();
        let st = &wb.book().calc.state;

        let mut dirty = st.dirty_list.clone();
        dirty.sort_unstable();
        dirty.dedup();
        let mut entered = st.entered.clone();
        entered.sort_unstable();
        entered.dedup();
        trace.push(format!(
            "{what}: {r} dirty={dirty:?} entered={entered:?} notices={notices:?}"
        ));
        trace.push(wb.debug_chain_keys());
        trace.push(formula_state(wb));
        trace.push(dump(wb));
    };
    let r = wb.full_recalc();
    note(&mut wb, &mut trace, "full", format!("{r:?}"));
    let mut copies: Vec<SheetId> = Vec::new();
    let mut done = Done::new();
    for step in 0..20 {
        let table = wb
            .model()
            .tables
            .iter()
            .find(|t| t.name == "Sales")
            .map(|t| t.rect);
        let what;
        let r = match (g.next(10), table) {
            (0, Some(t)) => {
                let to = t.r1 + 1 + g.next(3);
                what = format!("grow Sales to {to}");
                format!(
                    "{:?}",
                    wb.resize_table("Sales", Rect::new(t.r0, t.c0, to, t.c1))
                )
            }
            (1, Some(t)) if t.r1 > t.r0 + 2 => {
                let to = t.r1 - 1 - g.next(2).min(t.r1 - t.r0 - 2);
                what = format!("shrink Sales to {to}");
                format!(
                    "{:?}",
                    wb.resize_table("Sales", Rect::new(t.r0, t.c0, to, t.c1))
                )
            }
            (2, Some(t)) => {
                let at = t.r0 + 1 + g.next(t.r1 - t.r0);
                what = format!("insert row {at}");
                format!("{:?}", wb.insert_rows(s, at, 1 + g.next(2)))
            }
            (3, Some(t)) if t.r1 > t.r0 + 2 => {
                let at = t.r0 + 1 + g.next(t.r1 - t.r0 - 1);
                what = format!("delete row {at}");
                format!("{:?}", wb.delete_rows(s, at, 1))
            }
            (4, Some(_)) => {
                what = "delete Sales".to_string();
                format!("{:?}", wb.delete_table("Sales"))
            }
            (4 | 5, None) => {
                let t = Rect::new(0, 0, 4 + g.next(6), 3);
                what = format!("add Sales {t:?}");
                format!("{:?}", wb.add_table("Sales", s, t))
            }
            (5, Some(_)) => {
                let t = Rect::new(14, 1, 17 + g.next(3), 2);
                what = format!("add Extra on Data {t:?}");
                format!("{:?}", wb.add_table("Extra", d, t))
            }
            (6, _) => {
                let src = if g.next(2) == 0 { s } else { d };
                what = format!("copy sheet {src:?}");
                let r = wb.copy_sheet(src, None);
                if let Ok(id) = r {
                    copies.push(id);
                }
                format!("{r:?}")
            }
            (7, _) if !copies.is_empty() => {
                let id = copies.remove(g.next(copies.len() as u32) as usize);
                what = format!("delete copy {id:?}");
                format!("{:?}", wb.delete_sheet(id))
            }
            (8, _) => {
                let a = CellAddr::new(s, 1 + g.next(12), g.next(2));
                what = format!("set {a:?}");
                format!(
                    "Ok({:?})",
                    wb.set_value(a, Value::Number(g.next(90) as f64))
                )
            }
            _ => {
                let below = table.map_or(8, |t| t.r1 + 1);
                let a = CellAddr::new(s, below, g.next(2));
                what = format!("type under Sales {a:?}");
                format!("{:?}", wb.set_input(a, &format!("{}", g.next(40))))
            }
        };
        if r.starts_with("Ok") {
            done.insert(what.split(' ').take(2).collect::<Vec<_>>().join(" "));
        }
        note(&mut wb, &mut trace, &format!("{step} {what}"), r);
        if mode == CalcMode::Manual && step % 3 == 2 {
            let r = wb.recalc();
            note(
                &mut wb,
                &mut trace,
                &format!("recalc {step}"),
                format!("{r:?}"),
            );
        }
    }

    let r = wb.delete_sheet(d);
    note(&mut wb, &mut trace, "delete Data", format!("{r:?}"));
    let r = wb.set_value(CellAddr::new(s, 2, 0), Value::Number(7.0));
    note(&mut wb, &mut trace, "after", format!("{r:?}"));
    let st = wb.edit_stats();
    if reference {
        assert_eq!(st.copy_shared_trees, 0, "the reference arm shared a tree");
    } else if done.contains("copy sheet") {
        assert!(
            st.copy_shared_trees > 0 && st.copy_shared_texts > 0,
            "seed {seed}: a sheet copy shared no tree or text"
        );
    }
    (trace, st.retained_relinks, done)
}

type Done = std::collections::BTreeSet<String>;

fn compare(seed: u64, mode: CalcMode) -> (u64, Done) {
    let (t_old, n_old, _) = script(seed, true, mode);
    let (t_new, n_new, done) = script(seed, false, mode);
    assert_eq!(
        n_old, 0,
        "seed {seed}: the reference arm kept registrations"
    );
    assert_eq!(t_old.len(), t_new.len());
    for (i, (a, b)) in t_old.iter().zip(&t_new).enumerate() {
        if a != b {
            let at = a
                .bytes()
                .zip(b.bytes())
                .position(|(x, y)| x != y)
                .unwrap_or(0);
            let w = |s: &str| {
                let lo = s.floor_char_boundary(at.saturating_sub(120));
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
    (n_new, done)
}

#[test]
fn table_sheet_commands_match_full_relink_automatic() {
    let (mut kept, mut done) = (0, Done::new());
    for seed in 0..12 {
        let (k, d) = compare(seed, CalcMode::Automatic);
        kept += k;
        done.extend(d);
    }
    assert!(kept > 0, "the retained relink never ran");
    assert_eq!(done, all_kinds(), "commands that never succeeded");
}

#[test]
fn table_sheet_commands_match_full_relink_manual() {
    let (mut kept, mut done) = (0, Done::new());
    for seed in 40..52 {
        let (k, d) = compare(seed, CalcMode::Manual);
        kept += k;
        done.extend(d);
    }
    assert!(kept > 0, "the retained relink never ran in manual mode");
    assert_eq!(done, all_kinds(), "commands that never succeeded");
}

fn all_kinds() -> Done {
    [
        "grow Sales",
        "shrink Sales",
        "insert row",
        "delete row",
        "delete Sales",
        "add Sales",
        "add Extra",
        "copy sheet",
        "delete copy",
        "set CellAddr",
        "type under",
    ]
    .into_iter()
    .map(String::from)
    .collect()
}
