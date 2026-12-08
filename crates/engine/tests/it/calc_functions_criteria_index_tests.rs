use std::cmp::Ordering;
use xlcalc::{parse_cell_ref, Workbook};
use xlcalc_calc::functions::criteria::crit::{far, Op};
use xlcalc_core::number::cmp_numbers;
use xlcalc_core::x87;
use xlcalc_core::{Value, XlError};

use xlcalc_calc::functions::criteria::index::ColIndex;

struct Rng(u64);
impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    fn below(&mut self, n: u64) -> u64 {
        self.next() % n
    }
}

const OPS: [(Op, &str); 6] = [
    (Op::Eq, "="),
    (Op::Ne, "<>"),
    (Op::Lt, "<"),
    (Op::Le, "<="),
    (Op::Gt, ">"),
    (Op::Ge, ">="),
];

fn holds(op: Op, o: Ordering) -> bool {
    match op {
        Op::Eq => o == Ordering::Equal,
        Op::Ne => o != Ordering::Equal,
        Op::Lt => o == Ordering::Less,
        Op::Le => o != Ordering::Greater,
        Op::Gt => o == Ordering::Greater,
        Op::Ge => o != Ordering::Less,
    }
}

fn brute(cell: &Value, op: Op, x: f64) -> bool {
    match (op, cell) {
        (Op::Ne, Value::Number(n)) => cmp_numbers(*n, x) != Ordering::Equal,
        (Op::Ne, _) => true,
        (op, Value::Number(n)) => holds(op, cmp_numbers(*n, x)),
        _ => false,
    }
}

fn random_number(g: &mut Rng) -> f64 {
    match g.below(8) {
        0 => g.below(50) as f64,
        1 => g.below(50) as f64 / 10.0,
        2 => 0.1 + 0.2 + g.below(3) as f64 * 0.1,
        3 => (g.below(50) as f64) * (1.0 + (g.below(7) as f64 - 3.0) * 1e-14),
        4 => (g.below(50) as f64) * (1.0 + (g.below(9) as f64 - 4.0) * 1e-13),
        5 => -(g.below(20) as f64),
        6 => [0.0, -0.0, 1e-300, 1e300, -1e300, 123456789012345.0][g.below(6) as usize],
        _ => (g.below(1000) as f64) * 1e-3,
    }
}

fn random_cell(g: &mut Rng) -> Option<Value> {
    match g.below(20) {
        0 => None,
        1 => Some(Value::from("abc")),
        2 => Some(Value::Bool(g.below(2) == 0)),
        3 => Some(Value::Error(XlError::NA)),
        _ => Some(Value::Number(random_number(g))),
    }
}

fn bit(bits: &[u64], o: u32) -> bool {
    bits[(o >> 6) as usize] >> (o & 63) & 1 == 1
}

#[test]
fn select_matches_brute_force() {
    use xlcalc_model::workbook::{CellStore, Entry};
    let mut g = Rng(0xabcd_ef01_2345_6789);
    for round in 0..40 {
        let rows = 600 + g.below(900) as u32;
        let mut store = CellStore::new(xlcalc_model::workbook::StampSource::new());
        let mut col = vec![Value::Blank; rows as usize];
        for r in 0..rows {
            if let Some(v) = random_cell(&mut g) {
                if round % 2 == 0 && matches!(v, Value::Text(_)) {
                    continue;
                }
                col[r as usize] = v.clone();
                store.set(r + 3, 2, Entry::Const(v));
            }
        }
        let ix = ColIndex::build(&store, None, 2, 3, rows).expect("buildable");
        for _ in 0..400 {
            let base = random_number(&mut g);
            let x = match g.below(4) {
                0 => base,
                1 => base * (1.0 + (g.below(9) as f64 - 4.0) * 1e-13),
                2 => match &col[g.below(rows as u64) as usize] {
                    Value::Number(n) => *n,
                    _ => base,
                },
                _ => base + 0.5,
            };
            for (op, _) in OPS {
                let Some(bits) = ix.select(op, x) else {
                    assert!(op == Op::Eq && ix.has_text);
                    continue;
                };
                for o in 0..rows {
                    assert_eq!(
                        bit(&bits, o),
                        brute(&col[o as usize], op, x),
                        "round {round} offset {o} cell {:?} op {op:?} x {x:e}",
                        col[o as usize]
                    );
                }

                let total: u32 = bits.iter().map(|w| w.count_ones()).sum();
                let counted = (0..rows).filter(|&o| bit(&bits, o)).count() as u32;
                assert_eq!(total, counted);
            }
        }
        assert!(far(1.0, 2.0) && !far(1.0, 1.0));
    }
}

#[test]
fn formulas_match_brute_force_across_edits() {
    let mut g = Rng(0x1357_9bdf_0246_8ace);
    let rows = 1200u32;
    let mut wb = Workbook::empty();
    let s = wb.add_sheet("P").unwrap();
    let cell = |wb: &Workbook, a1: &str| parse_cell_ref(wb, a1, s).unwrap();
    let mut a: Vec<Option<Value>> = Vec::new();
    let mut b: Vec<Option<Value>> = Vec::new();
    let mut c: Vec<Option<Value>> = Vec::new();
    for r in 0..rows {
        let va = random_cell(&mut g);
        let vb = if g.below(400) == 0 {
            Some(Value::Error(XlError::DIV0))
        } else {
            match random_cell(&mut g) {
                Some(Value::Error(_)) => None,
                v => v,
            }
        };
        let vc = random_cell(&mut g);
        for (col, v, store) in [("A", &va, &mut a), ("B", &vb, &mut b), ("C", &vc, &mut c)] {
            if let Some(v) = v {
                let at = cell(&wb, &format!("{col}{}", r + 1));
                wb.set_value(at, v.clone());
            }
            store.push(v.clone());
        }
    }
    let last = rows;
    let val = |v: &Option<Value>| v.clone().unwrap_or(Value::Blank);
    let slots = ["E", "F", "G", "H"];
    for pass in 0..4 {
        if pass > 0 {
            for _ in 0..30 {
                let r = g.below(rows as u64) as usize;
                let nv = random_cell(&mut g);
                let (col, vec) = match g.below(3) {
                    0 => ("A", &mut a),
                    1 => ("B", &mut b),
                    _ => ("C", &mut c),
                };
                let at = cell(&wb, &format!("{col}{}", r + 1));
                wb.set_value(at, nv.clone().unwrap_or(Value::Blank));
                vec[r] = nv;
            }
        }
        for q in 0..60u32 {
            let (op, sym) = OPS[g.below(6) as usize];
            let (op2, sym2) = OPS[g.below(6) as usize];
            let x = (random_number(&mut g) * 1e4).round() / 1e4;
            let x = if x.abs() > 1e12 { 7.0 } else { x };
            let x2 = g.below(10) as f64;
            let crit = format!("{sym}{x}");
            let crit2 = format!("{sym2}{x2}");

            let x: f64 = crit[sym.len()..].parse().unwrap();
            let x2: f64 = crit2[sym2.len()..].parse().unwrap();
            let row = q + 1;
            let f = [
                format!("=SUMIF($A$1:$A${last},\"{crit}\",$B$1:$B${last})"),
                format!("=COUNTIF($A$1:$A${last},\"{crit}\")"),
                format!(
                    "=SUMIFS($B$1:$B${last},$A$1:$A${last},\"{crit}\",$C$1:$C${last},\"{crit2}\")"
                ),
                format!("=COUNTIFS($A$1:$A${last},\"{crit}\",$C$1:$C${last},\"{crit2}\")"),
            ];
            for (k, f) in f.iter().enumerate() {
                let at = cell(&wb, &format!("{}{row}", slots[k]));
                wb.set_formula(at, f).unwrap();
            }
            wb.full_recalc();
            let hold = |r: usize, with2: bool| {
                brute(&val(&a[r]), op, x) && (!with2 || brute(&val(&c[r]), op2, x2))
            };
            for (k, with2) in [(0, false), (2, true)] {
                let mut sum = 0.0;
                let mut err = None;
                for (r, bv) in b.iter().enumerate() {
                    match val(bv) {
                        Value::Number(n) if hold(r, with2) => sum = x87::add(sum, n),
                        Value::Error(e) if hold(r, with2) => {
                            err = Some(e);
                            break;
                        }
                        _ => {}
                    }
                }
                let at = cell(&wb, &format!("{}{row}", slots[k]));
                let want = err.map_or(Value::num(sum), Value::Error);
                assert_eq!(
                    format!("{:?}", wb.book().value(at)),
                    format!("{want:?}"),
                    "{}",
                    f[k]
                );
            }
            for (k, with2) in [(1, false), (3, true)] {
                let n = (0..rows as usize).filter(|&r| hold(r, with2)).count();
                let at = cell(&wb, &format!("{}{row}", slots[k]));
                assert_eq!(
                    format!("{:?}", wb.book().value(at)),
                    format!("{:?}", Value::Number(n as f64)),
                    "{}",
                    f[k]
                );
            }
        }
        assert!(
            wb.book().calc.col_index.built() > 0,
            "pass {pass}: no index was built"
        );
    }
}

#[test]
fn text_criteria_match_the_scan() {
    let pool = [
        "apple",
        "Apple",
        "APPLE",
        "apple pie",
        "Äpfel",
        "äpfel",
        "straße",
        "STRASSE",
        "strasse",
        "co-op",
        "coop",
        "co-op ",
        "",
        "5",
        "1/1/2020",
        "TRUE",
        "~x",
        "a*b",
        "a?b",
        "ab",
        "zebra",
        "ß",
        "ss",
        "\u{ad}x",
        "x\u{ad}",
        "x\u{ad}\u{ad}",
        " lead",
        "ǅ",
        "ǆ",
        "Ǆ",
        "İ",
        "ı",
        "I",
        "K",
        "k",
        "app*",
        "#N/A",
        "a~",
        "b",
        "B",
        "Zz",
        "é",
        "e",
        "É",
        "e\u{301}",
        "'q",
        "-1",
        "<x",
        ">=y",
    ];
    let crits = [
        "apple",
        "APPLE",
        "Apple pie",
        "app*",
        "*e",
        "a?p*",
        "~*",
        "*",
        "a~*b",
        "*pie*",
        "?",
        "co-op",
        "coop",
        "straße",
        "strasse",
        "STRASS?",
        "ß",
        "ss*",
        "x",
        "x*",
        "~x",
        "~~x",
        "a*b",
        "a?b",
        "a~",
        "a~*",
        "*~",
        "äpf*",
        "AEPFEL",
        "é",
        "e*",
        "É*",
        "zebra",
        "Z*",
        "b*",
        "I",
        "ı",
        "i*",
        "k",
        "K*",
        "\u{ad}x",
        "*\u{ad}",
        "zz",
        "ǆ",
        "Ǆ*",
        "'q",
        "*q",
        "?*",
        "??",
        "<x*",
        "-1",
        " lead",
        "lead",
        "#N/A*",
        "true*",
        "abc",
        "~",
        "**",
        "*a*b*",
    ];
    let ops = ["", "=", "<>", "<", "<=", ">", ">="];
    let mut g = Rng(0x2468_ace0_1357_9bdf);
    let rows = 1100u32;
    let mut wb = Workbook::empty();

    wb.settings_edit(|e| e.options().no_formula_index = true);
    let s = wb.add_sheet("P").unwrap();
    let cell = |wb: &Workbook, a1: &str| parse_cell_ref(wb, a1, s).unwrap();
    for r in 0..rows {
        let v = match g.below(30) {
            0 => None,
            1 => Some(Value::Number(g.below(10) as f64)),
            2 => Some(Value::Bool(g.below(2) == 0)),
            3 => Some(Value::Error(XlError::NA)),
            _ => Some(Value::from(pool[g.below(pool.len() as u64) as usize])),
        };
        if let Some(v) = v {
            for col in ["A", "D"] {
                let at = cell(&wb, &format!("{col}{}", r + 1));
                wb.set_value(at, v.clone());
            }
        }
        let at = cell(&wb, &format!("B{}", r + 1));
        wb.set_value(at, Value::Number(g.below(1000) as f64 / 8.0));
    }
    let at = cell(&wb, "A1");
    wb.set_value(at, Value::from("Mixed"));
    let at = cell(&wb, "D1");
    wb.set_formula(at, "=\"Mixed\"").unwrap();
    let last = rows;
    let row = 1;
    for pass in 0..2 {
        if pass == 1 {
            for _ in 0..20 {
                let r = g.below(rows as u64 - 1) + 2;
                let v = Value::from(pool[g.below(pool.len() as u64) as usize]);
                for col in ["A", "D"] {
                    let at = cell(&wb, &format!("{col}{r}"));
                    wb.set_value(at, v.clone());
                }
            }
        }
        for c in crits {
            for op in ops {
                let crit = format!("{op}{c}").replace('"', "\"\"");
                for (k, col) in ["A", "D"].into_iter().enumerate() {
                    let f = [
                        format!("=COUNTIF(${col}$1:${col}${last},\"{crit}\")"),
                        format!("=SUMIF(${col}$1:${col}${last},\"{crit}\",$B$1:$B${last})"),
                        format!(
                            "=COUNTIFS(${col}$1:${col}${last},\"{crit}\",$B$1:$B${last},\">50\")"
                        ),
                    ];
                    for (i, f) in f.iter().enumerate() {
                        let name = ["F", "G", "H", "I", "J", "K"][k * 3 + i];
                        let at = cell(&wb, &format!("{name}{row}"));
                        wb.set_formula(at, f).unwrap();
                    }
                }
                wb.full_recalc();
                for i in 0..3 {
                    let a = wb
                        .book()
                        .value(cell(&wb, &format!("{}{row}", ["F", "G", "H"][i])));
                    let d = wb
                        .book()
                        .value(cell(&wb, &format!("{}{row}", ["I", "J", "K"][i])));
                    assert_eq!(
                        format!("{a:?}"),
                        format!("{d:?}"),
                        "pass {pass} {crit:?} #{i}"
                    );
                }
            }
        }
    }
    let used = wb.book().calc.stats.text_selects;
    assert!(used > 500, "the text index answered only {used} criteria");
}
