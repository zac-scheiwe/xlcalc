use xlcalc::Workbook;
use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
use xlcalc_model::workbook::ext::ExtSheetData;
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

const FUNCS: &[(&str, u32, u32)] = &[
    ("SUM", 1, 3),
    ("SUBTOTAL", 2, 3),
    ("AGGREGATE", 3, 4),
    ("TEXTJOIN", 3, 4),
    ("CONCAT", 1, 3),
    ("CONCATENATE", 1, 3),
    ("LARGE", 2, 2),
    ("SMALL", 2, 2),
    ("PERCENTILE", 2, 2),
    ("MATCH", 2, 3),
    ("XMATCH", 2, 3),
    ("XLOOKUP", 3, 4),
    ("VLOOKUP", 3, 4),
    ("LOOKUP", 2, 3),
    ("INDEX", 2, 3),
    ("FILTER", 2, 3),
    ("NPV", 2, 3),
    ("XNPV", 3, 3),
    ("IRR", 1, 2),
    ("MODE", 1, 2),
    ("MEDIAN", 1, 3),
    ("AND", 1, 3),
    ("OR", 1, 3),
    ("XOR", 1, 2),
    ("SUMPRODUCT", 1, 2),
    ("MMULT", 2, 2),
    ("CORREL", 2, 2),
    ("TREND", 1, 3),
    ("LINEST", 1, 2),
    ("GCD", 1, 3),
    ("ROWS", 1, 1),
    ("COLUMNS", 1, 1),
    ("N", 1, 1),
    ("T", 1, 1),
    ("TYPE", 1, 1),
    ("ISREF", 1, 1),
    ("AREAS", 1, 1),
    ("TOCOL", 1, 3),
    ("VSTACK", 1, 3),
    ("HSTACK", 1, 2),
    ("CHOOSECOLS", 2, 3),
    ("TAKE", 2, 3),
    ("EXPAND", 2, 4),
    ("SORT", 1, 3),
    ("UNIQUE", 1, 2),
    ("TRANSPOSE", 1, 1),
    ("FREQUENCY", 2, 2),
    ("ARRAYTOTEXT", 1, 2),
    ("COUNTIF", 2, 2),
    ("SUMIF", 2, 3),
    ("CELL", 1, 2),
    ("VALUE", 1, 1),
    ("TEXT", 2, 2),
    ("SEARCH", 2, 3),
    ("REPT", 2, 2),
    ("DAYS", 2, 2),
    ("LEN", 1, 1),
    ("LEFT", 1, 2),
    ("TEXTSPLIT", 2, 3),
    ("COUNTA", 1, 3),
    ("MAX", 1, 3),
    ("ROW", 0, 1),
    ("OFFSET", 3, 5),
];

const ARGS: &[&str] = &[
    "A1",
    "B2",
    "C3",
    "D4",
    "A1:A5",
    "A1:C3",
    "B1:B8",
    "A2:E2",
    "$A$1:$E$8",
    "(A1:A2,C1:C2)",
    "(B2,D4)",
    "Sheet2:Sheet3!A1",
    "Sheet2:Sheet3!A1:B3",
    "Sheet2!A1:A4",
    "OFFSET(A1,{0;1},0)",
    "OFFSET(A1,{0,2},0,2,1)",
    "{1,2;3,4}",
    "{1,\"a\",TRUE}",
    "{3;1;2}",
    "#N/A",
    "1/0",
    "\"text\"",
    "\"2\"",
    "\"\"",
    "REPT(\"x\",300)",
    "REPT(\"7\",260)",
    "IFERROR(Z99,1)",
    "+Z99",
    "Z99",
    "TRUE",
    "FALSE",
    "3",
    "0",
    "-1",
    "2.5",
    "",
    "[src.xlsx]Data!A1:A3",
    "[src.xlsx]Data!B2",
    "IF({1,0},REPT(\"z\",300),\"s\")",
    "IF({1;0},A1,REPT(\"9\",270))",
    "IF({1,0},A1:A3,1)",
    "MAP({1,2},LAMBDA(x,IF(x=1,Z99,x)))",
    "SEQUENCE(3)",
];

const FIXED: &[&str] = &[
    "=SUBTOTAL(9,#N/A)",
    "=SUBTOTAL(0,#NAME?)",
    "=SUBTOTAL({0,9},#N/A)",
    "=SUBTOTAL({1,9},A1:A3,#DIV/0!)",
    "=SUBTOTAL(\"x\",#N/A)",
    "=SUBTOTAL(A1:A2,1/0)",
    "=SUBTOTAL(0,(A1:A2,C1:C2),#N/A)",
    "=SUBTOTAL(9,Sheet2:Sheet3!A1,#REF!)",
];

fn data_cell(g: &mut Rng, r: u32, c: u32) -> String {
    match g.next(14) {
        0 => "text".into(),
        1 => "=1/0".into(),
        2 => "TRUE".into(),
        3 => String::new(),
        4 => format!("=REPT(\"y\",{})", 250 + g.next(20)),
        5 => "=\"\"".into(),
        6 => "#N/A".into(),
        7 => format!("{}", g.next(9)),
        _ => format!("{}", (r * 7 + c * 3 + g.next(5)) % 23),
    }
}

fn scenario(seed: u64, walk: bool) -> (u32, u32) {
    let mut g = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ 0x105);
    let mk = |full: bool| {
        let mut wb = Workbook::new();
        wb.settings_edit(|e| e.options().full_arg_scans = full);
        wb.settings_edit(|e| e.set_multi_threaded(!walk));
        wb.set_mode(CalcMode::Manual);
        wb.add_sheet("Sheet2").unwrap();
        wb.add_sheet("Sheet3").unwrap();

        let l = wb.ext_edit(|e| {
            let l = e.link("src.xlsx");
            e.set_link(l, r"C:\d\src.xlsx", true);
            l
        });
        wb.ext_set_data(
            l,
            vec![ExtSheetData {
                name: "Data".into(),
                cells: (0..3)
                    .flat_map(|r| (0..3).map(move |c| (r, c, Value::Number(f64::from(r + c)))))
                    .collect(),
            }],
        );
        (wb, l)
    };
    let ((w0, l), (w1, _)) = (mk(false), mk(true));
    let mut wbs = [w0, w1];
    let sheets: Vec<_> = (0..3).map(|i| wbs[0].book().model.sheet_at(i).id).collect();
    let put = |wbs: &mut [Workbook; 2], at: CellAddr, t: &str| {
        for w in wbs.iter_mut() {
            let _ = w.set_input(at, t);
        }
    };
    for &s in &sheets {
        for r in 0..8 {
            for c in 0..5 {
                let t = data_cell(&mut g, r, c);
                if !t.is_empty() {
                    put(&mut wbs, CellAddr::new(s, r, c), &t);
                }
            }
        }
    }
    let s = sheets[0];
    let rows = 160;
    let mut formulas = 0;

    for (i, t) in FIXED.iter().enumerate() {
        put(&mut wbs, CellAddr::new(s, i as u32, 30), t);
    }
    for r in 0..rows {
        let (name, lo, hi) = FUNCS[g.next(FUNCS.len() as u32) as usize];
        let n = lo + g.next(hi - lo + 1);
        let args: Vec<&str> = (0..n)
            .map(|_| ARGS[g.next(ARGS.len() as u32) as usize])
            .collect();
        let call = format!("{name}({})", args.join(","));

        let (col, t) = match g.next(4) {
            0 => (8, format!("=1*{call}")),
            1 => (9, format!("=IFERROR({call},\"e\")")),
            _ => (7, format!("={call}")),
        };
        put(&mut wbs, CellAddr::new(s, r * 4, col), &t);
        formulas += 1;
        if g.next(6) == 0 {
            let rect = xlcalc_core::address::Rect::new(r * 4, 12, r * 4 + 1, 13);
            for w in wbs.iter_mut() {
                let _ = w.set_array_formula(s, rect, &format!("={call}"));
            }
        }
    }
    for w in wbs.iter_mut() {
        w.ext_edit(|e| e.set_link(l, r"C:\d\src.xlsx", false));
        w.full_recalc();
    }
    let mut values = 0;
    for &sh in &sheets {
        for r in 0..rows * 4 + 4 {
            for c in 0..40 {
                let at = CellAddr::new(sh, r, c);
                let (x, y) = (wbs[0].book().value(at), wbs[1].book().value(at));
                let (x, y) = (format!("{x:?}"), format!("{y:?}"));
                assert_eq!(x, y, "seed {seed} walk {walk}: {at:?}");
                if c >= 7 && !x.contains("Error") && x != "Blank" {
                    values += 1;
                }
            }
        }
    }
    (formulas, values)
}

#[test]
fn args_summary_matches_full_scans() {
    let (mut formulas, mut values) = (0, 0);
    for seed in 0..80 {
        let (f, v) = scenario(seed, seed % 3 == 0);
        formulas += f;
        values += v;
    }
    assert!(
        formulas > 12_000 && values > 3000,
        "{formulas} formulas, {values} values"
    );
}
