use xlcalc::edit::{sort::SortKey, sort::SortSpec};
use xlcalc::Workbook;
use xlcalc_core::address::{col_to_letters, CellAddr, Rect, SheetId};
use xlcalc_core::{Value, XlError};
use xlcalc_model::workbook::CalcMode;

struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    fn below(&mut self, n: usize) -> usize {
        (self.next() % n as u64) as usize
    }
}

fn pool() -> Vec<Value> {
    let long = "x".repeat(300);
    let long_up = "X".repeat(300);
    let long_other = format!("{}y", "x".repeat(299));
    let mut v = vec![
        Value::Number(0.0),
        Value::Number(-0.0),
        Value::Number(1.0),
        Value::Number(2.5),
        Value::Number(-7.0),
        Value::Number(1e300),
        Value::Number(1e-300),
        Value::Number(0.1 + 0.2),
        Value::Number(0.3),
        Value::Number(1e15),
        Value::Bool(true),
        Value::Bool(false),
        Value::Error(XlError::NA),
        Value::Error(XlError::VALUE),
        Value::Blank,
        Value::Blank,
    ];
    for t in [
        "a",
        "A",
        "b",
        "ab",
        "AB",
        "\u{e4}",
        "\u{c4}",
        "e\u{301}",
        "\u{e9}",
        "\u{df}",
        "ss",
        "SS",
        "\u{130}",
        "i",
        "I",
        "\u{131}",
        "k",
        "K",
        "\u{212a}",
        "",
        "1",
        "1.0",
        "TRUE",
        "#N/A",
        "z z",
        "z  z",
        "\u{ad}a",
        "a\u{ad}",
        "\u{1f600}",
        "\u{3c2}",
        "\u{3c3}",
        "\u{3a3}",
        "ae",
        "\u{e6}",
    ] {
        v.push(Value::text(t));
    }
    v.push(Value::text(long));
    v.push(Value::text(long_up));
    v.push(Value::text(long_other));
    v
}

fn misses() -> Vec<Value> {
    vec![
        Value::text("zz_miss"),
        Value::Number(123456.5),
        Value::text("a*"),
        Value::text("?"),
        Value::text("~a"),
        Value::text("*"),
        Value::text("a?"),
        Value::text("*b"),
    ]
}

struct Layout {
    wb: Workbook,
    s: SheetId,
    n: u32,
    keys: u32,
}

fn at(s: SheetId, r: u32, c: u32) -> CellAddr {
    CellAddr::new(s, r, c)
}

const KEY: u32 = 9;
const OUT: u32 = 10;

const PAIRS: u32 = 7;

impl Layout {
    fn new(rng: &mut Rng, n: u32, keys: u32) -> Layout {
        let mut wb = Workbook::new();
        wb.set_mode(CalcMode::Manual);
        let s = wb.model().sheet_at(0).id;
        let p = pool();
        for r in 0..n {
            let v = p[rng.below(p.len())].clone();
            for col in [0, 6] {
                if !matches!(v, Value::Blank) {
                    wb.set_value(at(s, r, col), v.clone());
                }
            }
            for col in [1, 7] {
                wb.set_value(at(s, r, col), Value::Number(r as f64 * 10.0));
            }
        }
        wb.set_input(at(s, n, 6), "=\"zzq~\"").unwrap();
        wb.set_value(at(s, n, 7), Value::Number(-1.0));
        let m = misses();
        for k in 0..keys {
            let v = if rng.below(5) == 0 {
                m[rng.below(m.len())].clone()
            } else {
                p[rng.below(p.len())].clone()
            };
            if !matches!(v, Value::Blank) {
                wb.set_value(at(s, k, KEY), v);
            }
        }
        let mut l = Layout { wb, s, n, keys };
        l.write_formulas();
        l
    }

    fn write_formulas(&mut self) {
        let n = self.n;
        for k in 0..self.keys {
            let j = format!("J{}", k + 1);
            for twin in [false, true] {
                let (a, b, end) = if twin {
                    ("G", "H", n + 1)
                } else {
                    ("A", "B", n)
                };
                let col = |i: u32| OUT + i * 2 + u32::from(twin);
                let f = [
                    format!("=MATCH({j},{a}$1:{a}${end},0)"),
                    format!("=VLOOKUP({j},{a}$1:{b}${end},2,FALSE)"),
                    format!("=XLOOKUP({j},{a}$1:{a}${end},{b}$1:{b}${end},\"nf\")"),
                    format!("=XLOOKUP({j},{a}$1:{a}${end},{b}$1:{b}${end},\"nf\",0,-1)"),
                    format!("=XMATCH({j},{a}$1:{a}${end},0,-1)"),
                    format!("=INDEX({b}$1:{b}${end},MATCH({j},{a}$1:{a}${end},0))"),
                    format!("=XMATCH({j},{a}$1:{a}${end})"),
                ];
                for (i, f) in f.iter().enumerate() {
                    self.wb
                        .set_input(at(self.s, k, col(i as u32)), f)
                        .unwrap_or_else(|e| panic!("{f}: {e}"));
                }
            }
        }
    }

    fn check(&mut self, what: &str) {
        self.wb.recalc();

        for k in 0..self.keys + 8 {
            for i in 0..PAIRS {
                let plain = self.wb.book().value(at(self.s, k, OUT + i * 2));
                let twin = self.wb.book().value(at(self.s, k, OUT + i * 2 + 1));
                assert_eq!(
                    format!("{plain:?}"),
                    format!("{twin:?}"),
                    "{what}: key {k} ({:?}) function {i}",
                    self.wb.book().value(at(self.s, k, KEY))
                );
            }
        }
    }
}

#[test]
fn random_lines_agree_with_the_scan() {
    let mut rng = Rng(0x9e3779b97f4a7c15);
    for trial in 0..60 {
        let n = 8 + rng.below(50) as u32;
        let mut l = Layout::new(&mut rng, n, 40);
        l.check(&format!("trial {trial}"));
    }
}

#[test]
fn edits_between_recalculations_show() {
    let mut rng = Rng(42);
    let mut l = Layout::new(&mut rng, 40, 30);
    l.check("first");
    let s = l.s;

    for round in 0..8 {
        let r = rng.below(40) as u32;
        match round % 4 {
            0 => {
                let key = l.wb.book().value(at(s, 0, KEY));
                for col in [0, 6] {
                    l.wb.set_value(at(s, r, col), key.clone());
                }
            }
            1 => {
                for col in [0, 6] {
                    l.wb.clear(at(s, r, col));
                }
            }
            2 => {
                for col in [0, 6] {
                    l.wb.set_value(at(s, r, col), Value::text("A"));
                }
            }
            _ => {
                for col in [0, 6] {
                    l.wb.set_value(at(s, r, col), Value::Number(2.5));
                }
            }
        }
        l.check(&format!("edit round {round}"));
    }
}

#[test]
fn structural_edits_and_sort() {
    let mut rng = Rng(7);
    let mut l = Layout::new(&mut rng, 40, 30);
    l.check("first");
    let s = l.s;
    l.wb.insert_rows(s, 10, 3).unwrap();
    l.check("insert rows inside the range");
    for (r, col) in [(11, 0), (11, 6), (12, 0), (12, 6)] {
        l.wb.set_value(at(s, r, col), Value::text("zz_miss"));
    }
    l.check("fill the inserted rows");
    l.wb.delete_rows(s, 5, 2).unwrap();
    l.check("delete rows inside the range");

    let spec = SortSpec {
        keys: vec![SortKey {
            index: 0,
            descending: false,
            color: None,
        }],
        ..SortSpec::default()
    };
    let last = 40 + 3 - 2 - 1;
    xlcalc::edit::sort::sort_range(&mut l.wb, s, Rect::new(0, 0, last, 1), &spec).unwrap();
    xlcalc::edit::sort::sort_range(&mut l.wb, s, Rect::new(0, 6, last, 7), &spec).unwrap();
    l.check("sort");
    l.wb.full_recalc();
    l.check("full recalc");
}

#[test]
fn horizontal_lines() {
    let mut rng = Rng(99);
    for trial in 0..30 {
        let mut wb = Workbook::new();
        wb.set_mode(CalcMode::Manual);
        let s = wb.model().sheet_at(0).id;
        let n = 8 + rng.below(40) as u32;
        let p = pool();
        for c in 0..n {
            let v = p[rng.below(p.len())].clone();
            for row in [60, 63] {
                if !matches!(v, Value::Blank) {
                    wb.set_value(at(s, row, c), v.clone());
                }
            }
            for row in [61, 64] {
                wb.set_value(at(s, row, c), Value::Number(c as f64));
            }
        }
        wb.set_input(at(s, 63, n), "=\"zzq~\"").unwrap();
        wb.set_value(at(s, 64, n), Value::Number(-1.0));
        let m = misses();
        let last = col_to_letters(n - 1);
        let last_t = col_to_letters(n);
        for k in 0..40u32 {
            let v = if rng.below(5) == 0 {
                m[rng.below(m.len())].clone()
            } else {
                p[rng.below(p.len())].clone()
            };
            if !matches!(v, Value::Blank) {
                wb.set_value(at(s, k, KEY), v);
            }
            let j = format!("J{}", k + 1);
            for (twin, (r1, r2, end)) in [(false, (61, 62, &last)), (true, (64, 65, &last_t))] {
                let f = [
                    format!("=MATCH({j},A{r1}:{end}{r1},0)"),
                    format!("=HLOOKUP({j},A{r1}:{end}{r2},2,FALSE)"),
                    format!("=XLOOKUP({j},A{r1}:{end}{r1},A{r2}:{end}{r2},\"nf\")"),
                    format!("=XLOOKUP({j},A{r1}:{end}{r1},A{r2}:{end}{r2},\"nf\",0,-1)"),
                ];
                for (i, f) in f.iter().enumerate() {
                    wb.set_input(at(s, k, OUT + i as u32 * 2 + u32::from(twin)), f)
                        .unwrap_or_else(|e| panic!("{f}: {e}"));
                }
            }
        }
        wb.recalc();
        for k in 0..40 {
            for i in 0..4 {
                let a = wb.book().value(at(s, k, OUT + i * 2));
                let b = wb.book().value(at(s, k, OUT + i * 2 + 1));
                assert_eq!(
                    format!("{a:?}"),
                    format!("{b:?}"),
                    "trial {trial} key {k} fn {i}"
                );
            }
        }
    }
}

#[test]
fn parallel_workers_share_the_index() {
    fn run(threads: usize) -> Vec<String> {
        let mut wb = Workbook::new();
        wb.set_mode(CalcMode::Manual);
        wb.settings_edit(|e| e.set_threads(threads));
        let s = wb.model().sheet_at(0).id;
        for r in 0..600u32 {
            wb.set_value(at(s, r, 0), Value::text(format!("Key{}", r % 450)));
            wb.set_value(at(s, r, 1), Value::Number(r as f64));
            wb.set_value(at(s, r, 2), Value::Number((r % 300) as f64));
            wb.set_value(at(s, r, 3), Value::Number(r as f64 * 3.0));
        }
        for i in 0..3200u32 {
            let col = 5 + i % 4;
            let row = i / 4;
            let f = match i % 4 {
                0 => format!("=MATCH(\"key{}\",$A$1:$A$600,0)", i % 500),
                1 => format!("=VLOOKUP({},$C$1:$D$600,2,FALSE)", i % 320),
                2 => format!("=XLOOKUP({},$C$1:$C$600,$B$1:$B$600,\"nf\",0,-1)", i % 320),
                _ => format!("=XMATCH(\"KEY{}\",$A$1:$A$600)", i % 500),
            };
            wb.set_input(at(s, row, col), &f).unwrap();
        }
        wb.full_recalc();
        (0..800u32)
            .flat_map(|r| (5..9u32).map(move |c| (r, c)))
            .map(|(r, c)| format!("{:?}", wb.book().value(at(s, r, c))))
            .collect()
    }
    let one = run(1);
    let all = run(0);
    assert_eq!(one, all);

    assert_eq!(one[0], "Number(1.0)");
    assert_eq!(one[2], "Number(302.0)");
}
