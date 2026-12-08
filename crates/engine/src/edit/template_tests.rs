use crate::Workbook;
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::locale::Locale;
use xlcalc_model::pastespecial::{PasteOp, PasteWhat};

struct Rng(u64);
impl Rng {
    fn next(&mut self, m: u32) -> u32 {
        self.0 = self
            .0
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        ((self.0 >> 33) % u64::from(m)) as u32
    }
    fn pick<'a>(&mut self, v: &[&'a str]) -> &'a str {
        v[self.next(v.len() as u32) as usize]
    }
}

fn reference() -> Workbook {
    let mut w = Workbook::new();
    w.calc.options.no_template = true;
    w.calc.options.eager_text = true;
    w
}

fn ref_text(g: &mut Rng) -> String {
    let col = g.pick(&["A", "B", "C", "D", "AB", "XFD", "Z"]);
    let row = g.pick(&["1", "2", "3", "7", "12", "100", "01"]);
    match g.next(4) {
        0 => format!("${col}${row}"),
        1 => format!("${col}{row}"),
        2 => format!("{col}${row}"),
        _ => format!("{col}{row}"),
    }
}

fn operand(g: &mut Rng) -> String {
    match g.next(10) {
        0 => g
            .pick(&["1", "2", "0.5", "12.25", "007", "1E5", "1.", ".5", "100000"])
            .into(),
        1 => g
            .pick(&[
                "Rate",
                "Rate1",
                "x",
                "TRUE",
                "\"s\"",
                "Sheet2!A1",
                "Missing!B2",
                "A0",
                "XFE1",
                "A1048577",
                "R1C1",
                "RC",
                "C3",
                "R2",
                "A1:B2",
                "A$5:A1",
                "$A1:A$3",
                "SUM(A$5:A1)",
                "B2+A$5:A1",
                "B2:A1",
                "{1,2}",
                "T[a]",
                "SUM(A1:A3)",
                "RATE(1,2,3)",
                "RAND()",
                "N(A1)",
                "SUM(A1:B2)",
                "SUM(A1,B2,3)",
                "SUM(A$1:$B3)+1",
                "SUM(A$1:B2)",
                "SUM(A2:B$1)",
                "SUM($A3:B$2)",
                "MAX(B$3:A1)",
                "IF(A1>2,B1,C1)",
                "MAX(A1:A3,B$2)",
                "AVERAGE($A$1:$B$3)",
                "ABS(-A1)",
                "ROUND(A1,2)",
                "COUNT(A:A)",
                "SUM(1:1)",
                "INDEX(A1:B3,2,1)",
                "VLOOKUP(A1,B1:C3,2,0)",
                "SUM(,A1)",
                "IF(A1,,B1)",
                "SUM(SUM(A1:A2),B1:B2)",
                "TODAY()",
                "ROW()",
                "ROW(A1)",
                "COLUMN()",
                "LOG10(A1)",
                "SUM(Sheet2!A1:B2)",
                "_xlfn.IFS(A1,1)",
                "SUM(A1:B2:C3)",
                "SUM(A1:A3 B1)",
                "SUM(A1",
                "sum(a1:a3)",
                "SUM((A1,B2))",
                "NA()",
                "SUMPRODUCT(A1:A3,B1:B3)",
                "TEXT(A1,\"0\")",
                "LET(x,1,x)",
                "Tax(A1)",
                "Rate(A1)",
                "MMULT(A1:B2,C1:D2)",
                "TRANSPOSE(A1:B2)",
                "SUM(A1:INDEX(B1:B9,2))",
                "CHOOSE(A1,B1,C1)",
                "OFFSET(A1,1,1)",
                "AND(A1>1,B1<2)",
                "XLOOKUP(A1,B1:B3,C1:C3)",
                "SORT(A1:A3)",
                "ISBLANK(A1)",
                "Sheet2!A$1",
                "'Sheet2'!A1",
                "'Sheet 2'!A1",
                "'it''s'!A1",
                "Sheet2!A1:B3",
                "Sheet2!A1:Sheet2!B3",
                "Sheet1!A1:Sheet2!B3",
                "Sheet1:Sheet2!A1",
                "Rate!A1",
                "x!B2",
                "Q!A1",
                "Missing!A$1",
                "SUM(Sheet2!A1:B2,Sheet1!C3)",
                "SUM(Sheet2!A$5:A1)",
                "SUM('Sheet 2'!A1:B2)*2",
                "IF(Sheet2!A1>2,'Sheet 2'!B1,0)",
                "Sheet2!Rate",
                "Sheet2! A1",
                "\"k\"",
                "\"\"",
                "\"a \"\"q\"\" b\"",
                "\"A1\"",
                "\"Sheet2!A1\"",
                "\"1E5\"",
                "\"(\"",
                "\"abc",
                "LEN(SUBSTITUTE(A1,\"k\",\"\"))",
                "UPPER(LEFT(A1,3))&MID(A1,4,9)&FIND(\"y\",A1)",
                "TEXT(A1,\"0.00\")",
                "IF(A1=\"x\",B1,\"no\")",
                "A1&\"  \"&B1",
                "INDIRECT(\"A1\")",
                "COUNTIF(A1:A3,\">1\")",
                "\"x\"!A1",
                "\"a\" \"b\"",
                "SUM(\"1\",A1)",
                "ROW(\"A1\")",
                "T(\"abc\")",
                "SUM( A1 , B2 )",
                "SUM(A1, B2)",
                "SUM(A1:B2) ",
                "A1 + B1",
                "A1 B1",
                "SUM(A1:A3 B1:B3)",
                "IF( A1 > 2 , B1 , 0 )",
                "ROUND(A1,  2)",
                "SUM (A1)",
                "SUM(Sheet2!A1 ,B2)",
                "SUM(A1  )",
                "( A1 )",
                "LET(x,A1,x+1)",
                "LET(y,A1,y+1)",
                "LET(x,A1,y,B2,x*y+x)",
                "LET(Rate,A1,Rate*2)",
                "LET(x,1,Rate)",
                "LET(c,A1,c+1)",
                "LET(a1,2,a1)",
                "LET(x,A1:B2,SUM(x))",
                "SUM(MAP(A1:B1,LAMBDA(v,v*2)))",
                "REDUCE(0,A1:B2,LAMBDA(a,v,a+v))",
                "REDUCE(0,A1:B2,LAMBDA(b,v,b+v))",
                "LAMBDA(q,q+1)(A1)",
                "LAMBDA(q,q+1)",
                "IFS(A1<2,\"a\",TRUE,\"c\")",
                "IFS(A1<2,\"a\",FALSE,\"c\")",
                "IF(A1,true,FALSE)",
                "TEXTJOIN(\",\",TRUE,A1:C1)",
                "VLOOKUP(A1,A1:B3,2,FALSE)",
                "VLOOKUP(A1,A1:B3,2,TRUE)",
                "MATCH(B1,{1,5,10},0)",
                "MATCH(B1,{1,5,11},0)",
                "MATCH(B1,{1;5;10},0)",
                "SUM({1,2;3,4})",
                "INDEX({\"a}\",TRUE;#N/A,-1.5E3},2,1)",
                "{1,2}",
                "Rate:A1",
                "x.y",
            ])
            .into(),
        _ => ref_text(g),
    }
}

fn typed(g: &mut Rng) -> String {
    let ops = ["+", "-", "*", "/", "^", "&", "=", "<>", "<", ">=", "<="];
    let mut s = String::from("=");
    for i in 0..1 + g.next(3) {
        if i > 0 {
            s.push_str(g.pick(&ops));
        }
        match g.next(8) {
            0 => s.push_str(&format!("({})", operand(g))),
            1 => s.push_str(&format!("-{}", operand(g))),
            2 => s.push_str(&format!("{}%", operand(g))),
            3 => s.push_str(&format!("{} ", operand(g))),
            4 => s.push_str(&format!(" {}", operand(g))),
            _ => s.push_str(&operand(g)),
        }
    }
    s
}

fn dump(w: &Workbook) -> String {
    let mut out = String::new();
    let mut ids: Vec<_> = w.model.formula_ids().collect();
    ids.sort_unstable();
    for fid in ids {
        let f = w.model.formula(fid);
        let fh = w.model.hot(fid);
        out += &format!(
            "{fid} {:?} seq={} text={:?} ft={:?} tree={:?} dyn={:?} vol={} precs={:?} v={:?}\n",
            f.addr,
            fh.seq,
            w.book().cell_text(fid),
            w.book().formula_text(f.addr),
            f.formula.root,
            f.formula.dynamic.get(),
            f.formula.volatile,
            f.precedents,
            f.value
        );
    }
    out += &format!("hidden={:?}\n", w.model.names.hidden().collect::<Vec<_>>());
    out
}

fn scenario(seed: u64) -> u64 {
    let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x7e57);
    let mut a = Workbook::new();
    let mut b = reference();
    let first = a.model.sheet_at(0).id;
    a.add_sheet("Sheet2").ok();
    b.add_sheet("Sheet2").ok();
    for step in 0..60 + g.next(80) {
        let ids: Vec<_> = a.model.sheets().map(|s| s.id).collect();
        let sh = ids[g.next(ids.len() as u32) as usize];
        let at = CellAddr::new(sh, g.next(14), g.next(5));
        let what;
        let both = |a: &mut Workbook, b: &mut Workbook, f: &dyn Fn(&mut Workbook) -> String| {
            let (x, y) = (f(a), f(b));
            assert_eq!(x, y, "result differs, seed {seed} step {step}");
        };
        match g.next(25) {
            22..=24 => {
                let (h, w_) = (1 + g.next(3), 1 + g.next(3));
                let src = Rect::new(at.row, at.col, at.row + h - 1, at.col + w_ - 1);
                let dsh = ids[g.next(ids.len() as u32) as usize];
                let dst = CellAddr::new(dsh, g.next(14), g.next(5));
                let spec = xlcalc_model::pastespecial::PasteSpecial {
                    what: [PasteWhat::All, PasteWhat::Formulas, PasteWhat::Values]
                        [g.next(3) as usize],
                    op: if g.next(6) == 0 {
                        PasteOp::Add
                    } else {
                        PasteOp::None
                    },
                    skip_blanks: g.next(5) == 0,
                    transpose: g.next(4) == 0,
                };
                what = format!("paste {sh:?} {src:?} -> {dst:?} {:?}", spec.what);
                both(&mut a, &mut b, &|w| {
                    format!(
                        "{:?}",
                        w.paste_special(
                            sh,
                            src,
                            dsh,
                            Rect::new(dst.row, dst.col, dst.row, dst.col),
                            &spec
                        )
                        .map(|r| (r.evaluations, r.changed))
                        .map_err(|e| e.to_string())
                    )
                });
            }
            19 => {
                let (abs, k) = (1 + g.next(8), g.next(9) as i64 - 4);
                let call = g.pick(&["SUM", "MAX", "COUNT"]);
                what = format!("sweep {at:?} {call} ${abs} {k}");
                both(&mut a, &mut b, &|w| {
                    let mut r = String::new();
                    for row in (0..16u32).rev() {
                        let far = i64::from(row) + 1 + k;
                        if far >= 1 {
                            let t = format!("={call}(A${abs}:B{far})");
                            let at = CellAddr::new(sh, row, 2);
                            r += &format!("{:?}", w.set_input(at, &t).is_ok());
                        }
                    }
                    r
                });
            }
            20 => {
                let t = typed(&mut g);
                what = format!("legacy enter {at:?} {t}");
                both(&mut a, &mut b, &|w| {
                    format!("{:?}", legacy_entry(w, at, &t).is_ok())
                });
            }
            0..=9 => {
                let t = typed(&mut g);
                what = format!("enter {at:?} {t}");
                both(&mut a, &mut b, &|w| {
                    format!("{:?}", w.set_input(at, &t).is_ok())
                });
            }
            10..=12 => {
                let n = 1 + g.next(6);
                let (up, side) = (g.next(3) == 0, g.next(4) == 0);
                what = format!("fill {at:?} x{n} up={up} side={side}");
                both(&mut a, &mut b, &|w| {
                    let mut r = String::new();
                    for k in 1..=n {
                        let d = match (up, side) {
                            (_, true) => CellAddr::new(sh, at.row, (at.col + k).min(15)),
                            (true, _) if at.row >= k => CellAddr::new(sh, at.row - k, at.col),
                            (true, _) => continue,
                            _ => CellAddr::new(sh, at.row + k, at.col),
                        };
                        r += &format!(
                            "{:?}",
                            w.copy_range(sh, Rect::cell(at.row, at.col), d).is_ok()
                        );
                    }
                    r
                });
            }
            13 => {
                what = format!("clear {at:?}");
                both(&mut a, &mut b, &|w| {
                    format!("{:?}", w.clear(at).evaluations)
                });
            }
            14 => {
                let name = g
                    .pick(&["Sheet2", "Missing", "Rate", "x", "Sheet 2", "it's"])
                    .to_string();
                what = format!("add sheet {name}");
                both(&mut a, &mut b, &|w| {
                    format!("{:?}", w.add_sheet(&name).is_ok())
                });
            }
            15 => {
                let from = g
                    .pick(&["Sheet2", "Missing", "Rate", "x", "Sheet 2", "it's"])
                    .to_string();
                let to = g
                    .pick(&["Sheet2", "Missing", "Rate", "x", "Q", "Sheet 2", "it's"])
                    .to_string();
                what = format!("rename {from} {to}");
                both(&mut a, &mut b, &|w| {
                    let id = w.model.sheets().find(|s| s.name == from).map(|s| s.id);
                    format!("{:?}", id.map(|i| w.rename_sheet(i, &to).is_ok()))
                });
            }
            16 => {
                let from = g
                    .pick(&["Sheet2", "Missing", "Rate", "x", "Sheet 2", "it's"])
                    .to_string();
                what = format!("delete {from}");
                both(&mut a, &mut b, &|w| {
                    let id = w.model.sheets().find(|s| s.name == from).map(|s| s.id);
                    format!("{:?}", id.map(|i| w.delete_sheet(i).is_ok()))
                });
            }
            17 => {
                let name = g
                    .pick(&["Rate", "Rate1", "x", "AB1", "SUM", "Tax"])
                    .to_string();
                let to = g
                    .pick(&["=Sheet1!$A$1", "=1+1", "=Sheet1!B2", "=LAMBDA(a,a+1)"])
                    .to_string();
                what = format!("name {name} {to}");
                both(&mut a, &mut b, &|w| {
                    format!("{:?}", w.define_name(&name, &to, None).is_ok())
                });
            }
            18 => {
                what = "locale".into();
                let de = g.next(2) == 0;
                both(&mut a, &mut b, &|w| {
                    let mut l = Locale::en_us();
                    if de {
                        l.decimal_sep = ',';
                        l.thousands_sep = '.';
                    }
                    format!("{:?}", w.set_locale(l).evaluations)
                });
            }
            _ => {
                what = format!("insert row {}", at.row);
                both(&mut a, &mut b, &|w| {
                    format!("{:?}", w.insert_rows(first, at.row, 1).is_ok())
                });
            }
        }
        let (x, y) = (dump(&a), dump(&b));
        assert!(
            x == y,
            "state differs, seed {seed} step {step} after {what}\n--- cache\n{x}\n--- reference\n{y}"
        );
    }
    a.model.templates.hits + 1000 * a.model.templates.call_hits
}

#[test]
fn deleting_a_sheet_reprints_the_text_of_formulas_that_named_it() {
    let mut w = Workbook::new();
    let first = w.model.sheet_at(0).id;
    let s2 = w.add_sheet("Sheet2").unwrap();
    let x = w.add_sheet("x").unwrap();
    let at = CellAddr::new(x, 7, 3);
    w.set_input(at, "=A1-(SUM(Sheet2!A1:B2))/$B$3").unwrap();
    w.delete_sheet(s2).unwrap();
    let f = w.model.formula_ids().next().unwrap();
    assert_eq!(&*w.book().cell_text(f), "A1-(SUM(#REF!A1:B2))/$B$3");
    assert!(w.insert_rows(first, 8, 1).is_ok());
}

#[test]
fn template_cache_matches_the_ordinary_entry() {
    let mut hits = 0;
    let seeds: u64 = std::env::var("TEMPLATE_SEEDS")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(300);
    for seed in 0..seeds {
        let t = std::time::Instant::now();
        hits += scenario(seed);
        if t.elapsed().as_secs() >= 2 {
            eprintln!("seed {seed} took {:?}", t.elapsed());
        }
    }
    assert!(
        hits % 1000 > 100 || hits > 500,
        "the cache answered only {hits} entries"
    );
    assert!(hits >= 1000, "no call shape was answered from the cache");
}

#[test]
fn keys_are_the_host_relative_shape() {
    let mut w = Workbook::new();
    let s = w.model.sheet_at(0).id;
    let s2 = w.add_sheet("Other").unwrap();
    let k = |w: &mut Workbook, t: &str, r, c| w.template_key(t, CellAddr::new(s, r, c));
    assert_eq!(k(&mut w, "A1+1", 1, 0), k(&mut w, "A2+1", 2, 0));
    assert_ne!(k(&mut w, "A1+1", 1, 0), k(&mut w, "A1+1", 2, 0));
    assert_eq!(k(&mut w, "$A$1+1", 1, 0), k(&mut w, "$A$1+1", 5, 3));

    assert!(k(&mut w, "SUM(A1:A2)", 1, 0).is_some());
    assert_eq!(k(&mut w, "SUM(A1:A2)", 1, 0), k(&mut w, "SUM(A2:A3)", 2, 0));
    assert_ne!(k(&mut w, "SUM(A1:A2)", 1, 0), k(&mut w, "SUM(A1:A2)", 2, 0));
    assert_ne!(k(&mut w, "SUM(A1)", 1, 0), k(&mut w, "MAX(A1)", 1, 0));
    let t2 = CellAddr::new(s2, 1, 0);
    assert_ne!(
        k(&mut w, "SUM(A1:A2)", 1, 0),
        w.template_key("SUM(A1:A2)", t2)
    );

    assert!(k(&mut w, "SUM(Other!A1)", 1, 0).is_some());
    assert!(k(&mut w, "'Other'!A1+1", 1, 0).is_some());
    assert_ne!(
        k(&mut w, "Other!A1+1", 1, 0),
        k(&mut w, "'Other'!A1+1", 1, 0)
    );
    assert_eq!(k(&mut w, "Other!A1+1", 1, 0), k(&mut w, "OTHER!A2+1", 2, 0));
    assert_ne!(k(&mut w, "Other!A1+1", 1, 0), k(&mut w, "A1+1", 1, 0));
    assert!(k(&mut w, "SUM(A1 )", 1, 0).is_some());
    assert_ne!(k(&mut w, "SUM(A1 )", 1, 0), k(&mut w, "SUM(A1)", 1, 0));
    assert_ne!(k(&mut w, "A1 +1", 1, 0), k(&mut w, "A1+1", 1, 0));

    assert!(k(&mut w, "\"x\"", 1, 0).is_some());
    assert_ne!(k(&mut w, "LEN(\"x\")", 1, 0), k(&mut w, "LEN(\"y\")", 1, 0));
    assert_eq!(
        k(&mut w, "LEN(\"a\"\"b\")&A1", 1, 0),
        k(&mut w, "LEN(\"a\"\"b\")&A2", 2, 0)
    );
    for t in [
        "SUM(Nowhere!A1)",
        "'Nowhere'!A1",
        "'Other!A1",
        "'Other'A1",
        "1x!A1",
        "1E5",
        "XFE1",
        "A0",
        "\"x",
        "\"a\u{1}b\"",
        "R1C1",
        "LET(rc,1,rc)",
        "Rate:B2",
        "SUM(A:A)",
        "{1,$A$1}",
        "{1,2",
    ] {
        assert_eq!(k(&mut w, t, 1, 0), None, "{t}");
    }

    assert!(k(&mut w, "Rate", 1, 0).is_some());
    assert!(k(&mut w, "IF(A1,TRUE,0)", 1, 0).is_some());
    assert_eq!(
        k(&mut w, "LET(x,A1,x+1)", 1, 0),
        k(&mut w, "LET(x,A2,x+1)", 2, 0)
    );
    for (p, q) in [
        ("LET(x,A1,x+1)", "LET(y,A1,y+1)"),
        ("LET(x,A1,x+1)", "LET(X,A1,X+1)"),
        ("LAMBDA(v,v+1)(A1)", "LAMBDA(w,w+1)(A1)"),
        ("IF(A1,TRUE,0)", "IF(A1,FALSE,0)"),
        ("IF(A1,TRUE,0)", "IF(A1,true,0)"),
        ("MATCH(A1,{1,2},0)", "MATCH(A1,{1,3},0)"),
        ("MATCH(A1,{1,2},0)", "MATCH(A1,{1;2},0)"),
        ("MATCH(A1,{1,2},0)", "MATCH(A1,{1,2,3},0)"),
        ("MATCH(A1,{\"a\"},0)", "MATCH(A1,{\"b\"},0)"),
    ] {
        assert!(k(&mut w, p, 1, 0).is_some(), "{p}");
        assert_ne!(k(&mut w, p, 1, 0), k(&mut w, q, 1, 0), "{p} {q}");
    }

    let hits = w.model.templates.hits;
    for r in 1..4 {
        let _ = w.set_input(CellAddr::new(s, r, 3), &format!("=LET(a{r},1,a{r})+B{r}"));
    }
    assert_eq!(w.model.templates.hits, hits);
}

#[test]
fn booleans_arrays_let_and_lambda_share_one_tree() {
    use std::collections::HashSet;
    let shapes: &[&str] = &[
        "=LET(x,A{r}*2,y,B{r}+1,x*y+x)",
        "=LET(z,A{r}*2,y,B{r}+1,z*y+z)",
        "=LET(x,A{r}*2,y,B{r}+1,x*y-x)",
        "=IFS(A{r}<10,\"a\",A{r}<50,\"b\",TRUE,\"c\")",
        "=IFS(A{r}<10,\"a\",A{r}<50,\"b\",FALSE,\"c\")",
        "=SUM(MAP(A{r}:B{r},LAMBDA(v,v*2)))",
        "=SUM(MAP(A{r}:B{r},LAMBDA(w,w*2)))",
        "=REDUCE(0,A{r}:B{r},LAMBDA(a,v,a+v))",
        "=LAMBDA(q,q+A{r})(B{r})",
        "=TEXTJOIN(\",\",TRUE,A{r}:C{r})",
        "=TEXTJOIN(\",\",FALSE,A{r}:C{r})",
        "=VLOOKUP(B{r},$A$1:$B$30,2,FALSE)",
        "=VLOOKUP(B{r},$A$1:$B$30,2,TRUE)",
        "=ISNUMBER(MATCH(B{r},{1,5,10,50},0))",
        "=ISNUMBER(MATCH(B{r},{1,5,11,50},0))",
        "=ISNUMBER(MATCH(B{r},{1;5;10;50},0))",
        "=INDEX({\"a\",TRUE;#N/A,-1.5E1},MOD(A{r},2)+1,1)",
    ];
    let rows = 30u32;
    let mut a = Workbook::new();
    let mut b = reference();
    let s = a.model.sheet_at(0).id;
    let fill = |w: &mut Workbook, k: u32| {
        for r in 0..rows {
            let x = f64::from((r * 7 + k * 13) % 60);
            let y = f64::from((r * 11 + k) % 55);
            w.set_value(CellAddr::new(s, r, 0), xlcalc_core::Value::Number(x));
            w.set_value(CellAddr::new(s, r, 1), xlcalc_core::Value::Number(y));
            w.set_value(
                CellAddr::new(s, r, 2),
                xlcalc_core::Value::from(format!("t{}", r % 4).as_str()),
            );
        }
    };

    let mut cached = Vec::new();
    for w in [&mut b, &mut a] {
        fill(w, 0);
        cached.clear();
        for (c, shape) in shapes.iter().enumerate() {
            for r in 0..rows {
                let t = shape.replace("{r}", &(r + 1).to_string());
                w.set_input(CellAddr::new(s, r, 4 + c as u32), &t).unwrap();
            }
            let last = CellAddr::new(s, rows - 1, 4 + c as u32);
            cached.push(w.legacy_template_key(last).is_some());
        }
    }
    assert_eq!(dump(&a), dump(&b));

    for (c, shape) in shapes.iter().enumerate() {
        assert!(cached[c], "{shape}: not cached");
        let trees: HashSet<usize> = (0..rows)
            .map(|r| {
                let fid = a
                    .model
                    .formula_at(CellAddr::new(s, r, 4 + c as u32))
                    .unwrap();
                std::sync::Arc::as_ptr(&a.model.formula(fid).formula) as usize
            })
            .collect();
        assert!(trees.len() <= 2, "{shape}: {} trees", trees.len());
    }

    for k in 1..4 {
        for w in [&mut a, &mut b] {
            fill(w, k);
            w.full_recalc();
        }
        assert_eq!(dump(&a), dump(&b), "inputs {k}");
    }
}

#[test]
fn a_name_defined_between_two_entries_reaches_the_cached_call_shape() {
    for name in ["SUM", "ABS", "Tax"] {
        let mut a = Workbook::new();
        let mut b = reference();
        let s = a.model.sheet_at(0).id;
        for step in 0..6 {
            for w in [&mut a, &mut b] {
                let t = format!("={name}(A{})+1", step + 1);
                let _ = w.set_input(CellAddr::new(s, step + 1, 2), &t);
                if step == 2 {
                    let _ = w.define_name(name, "=LAMBDA(x,x*2)", None);
                }
            }
            assert_eq!(dump(&a), dump(&b), "{name} step {step}");
        }
        assert!(a.model.templates.call_hits > 0 || name == "Tax", "{name}");
    }
}

#[test]
fn the_entry_mode_is_part_of_the_call_key() {
    let shapes = [
        "=TRANSPOSE($A$1:$B$1)",
        "=$A$1:$B$1*2",
        "=SUM($A$1:$B$1)",
        "=INDEX($A$1:$B$1,1,1)",
        "=MMULT($A$1:$B$1,$A$1:$B$1)",
    ];
    for legacy_first in [true, false] {
        let mut a = Workbook::new();
        let mut b = reference();
        a.add_sheet("S2").unwrap();
        b.add_sheet("S2").unwrap();
        let ids: Vec<_> = a.model.sheets().map(|s| s.id).collect();
        for (n, shape) in shapes.iter().enumerate() {
            for (k, sh) in ids.iter().enumerate() {
                for step in 0..4u32 {
                    let t = shape.replace("{0}", &(step + 1).to_string());
                    let legacy = (step % 2 == 0) == legacy_first;
                    for w in [&mut a, &mut b] {
                        let at = CellAddr::new(*sh, step + 6, n as u32 + 2 * k as u32);
                        let _ = if legacy {
                            legacy_entry(w, at, &t).is_ok()
                        } else {
                            w.set_input(at, &t).is_ok()
                        };
                    }
                    assert_eq!(dump(&a), dump(&b), "{t} legacy={legacy} sheet {k}");
                }
            }
        }
    }
}

#[test]
fn paste_special_shares_the_source_tree_and_matches_the_ordinary_paste() {
    let run = |w: &mut Workbook| {
        let s1 = w.model.sheet_at(0).id;
        let s2 = w.add_sheet("Other").unwrap();
        for r in 0..6 {
            w.set_input(CellAddr::new(s1, r, 0), &(r + 1).to_string())
                .unwrap();
            w.set_input(
                CellAddr::new(s1, r, 1),
                &format!("=SUM(A{0}:A{1})*2+$A$1", r + 1, r + 2),
            )
            .unwrap();
        }

        w.set_input(CellAddr::new(s1, 7, 1), "=A1+B1").unwrap();
        w.set_input(CellAddr::new(s1, 8, 1), "=SUM(A$5:A1)")
            .unwrap();
        let src = Rect::new(0, 1, 8, 1);
        let spec = xlcalc_model::pastespecial::PasteSpecial::default();
        let mut log = String::new();
        for (sh, r, c) in [(s1, 0, 3), (s2, 2, 2), (s1, 20, 1), (s1, 0, 0)] {
            let res = w.paste_special(s1, src, sh, Rect::new(r, c, r, c), &spec);
            log += &format!(
                "{:?}\n",
                res.map(|x| (x.evaluations, x.changed))
                    .map_err(|e| e.to_string())
            );
        }
        w.set_input(CellAddr::new(s1, 1, 0), "50").unwrap();
        log + &dump(w)
    };
    let mut a = Workbook::new();
    let mut b = reference();
    let (x, y) = (run(&mut a), run(&mut b));
    assert_eq!(x, y);
    assert!(
        a.model.templates.hits >= 8,
        "paste shared only {} trees",
        a.model.templates.hits
    );
    assert_eq!(b.model.templates.hits, 0);
}

#[test]
fn a_cached_area_is_reordered_for_the_host_it_lands_on() {
    let mut a = Workbook::new();
    let mut b = reference();
    let s = a.model.sheet_at(0).id;
    for (abs, k) in [(1i64, -9i64), (1, -1), (5, 0), (3, 2), (6, -4)] {
        for row in (0..16i64).rev() {
            let t = format!("=SUM(A${abs}:B{})", row + 1 + k);
            if row + 1 + k < 1 {
                continue;
            }
            for w in [&mut a, &mut b] {
                w.set_input(CellAddr::new(s, row as u32, 2), &t).unwrap();
            }
            assert_eq!(dump(&a), dump(&b), "{t} at row {row}");
        }
    }
    assert!(a.model.templates.call_hits > 0, "no shape was answered");

    for hosts in [
        [(2u32, "A2:B$1", "A$1:B2"), (10, "A10:B$1", "A$1:B10")],
        [(10, "A10:B$1", "A$1:B10"), (2, "A2:B$1", "A$1:B2")],
    ] {
        let mut w = Workbook::new();
        let s = w.model.sheet_at(0).id;
        for (row, typed, want) in hosts {
            w.set_input(CellAddr::new(s, row, 2), &format!("=SUM({typed})"))
                .unwrap();
            assert_eq!(
                w.book().formula_text(CellAddr::new(s, row, 2)).as_deref(),
                Some(format!("=SUM({want})").as_str())
            );
        }
    }
}

#[test]
fn sheet_prefixed_and_spaced_shapes_are_answered_from_the_cache() {
    let mut a = Workbook::new();
    let mut b = reference();
    let s = a.model.sheet_at(0).id;
    for w in [&mut a, &mut b] {
        w.add_sheet("Data").unwrap();
        w.add_sheet("My Data").unwrap();
        for r in 0..40u32 {
            let n = r + 1;
            for t in [
                format!("=SUM(Data!A{n}:B{n})"),
                format!("=IF(A{n} > 0, 'My Data'!B{n}, 0)"),
                "=MAX(Data!$A$1:$A$100) * 2".to_string(),
                format!("=ABS(A{n}) + ROUND(Data!B{n}, 2)"),
            ] {
                let col = [0u32, 1, 2, 3][(r as usize) % 4] + 4 * ((t.len() as u32) % 2);
                w.set_input(CellAddr::new(s, r, 8 + col), &t).unwrap();
            }
        }
    }
    assert_eq!(dump(&a), dump(&b));
    assert!(
        a.model.templates.call_hits >= 100,
        "{}",
        a.model.templates.call_hits
    );

    let id = a.model.sheets().find(|x| x.name == "Data").unwrap().id;
    for w in [&mut a, &mut b] {
        w.rename_sheet(id, "Moved").unwrap();
        w.set_input(CellAddr::new(s, 50, 0), "=SUM(Moved!A1:B2)")
            .unwrap();
        w.set_input(CellAddr::new(s, 51, 0), "=SUM(Data!A1:B2)")
            .unwrap();
    }
    assert_eq!(dump(&a), dump(&b));
}

#[test]
fn string_literals_are_part_of_the_call_key() {
    let mut a = Workbook::new();
    let mut b = reference();
    let s = a.model.sheet_at(0).id;
    for w in [&mut a, &mut b] {
        for r in 0..40u32 {
            let n = r + 1;
            w.set_value(CellAddr::new(s, r, 0), xlcalc_core::Value::from("key7"));
            for (k, t) in [
                format!("=UPPER(LEFT(A{n},3))&MID(A{n},4,9)&LEN(SUBSTITUTE(A{n},\"k\",\"\"))&FIND(\"y\",A{n})"),
                format!("=UPPER(LEFT(A{n},3))&MID(A{n},4,9)&LEN(SUBSTITUTE(A{n},\"e\",\"\"))&FIND(\"y\",A{n})"),
                format!("=A{n}&\"a \"\"q\"\"\""),
                format!("=A{n}&\"a \"\"r\"\"\""),
                format!("=IF(A{n}=\"key7\",\"yes\",\"no\")"),
            ]
            .into_iter()
            .enumerate()
            {
                w.set_input(CellAddr::new(s, r, 3 + k as u32), &t).unwrap();
            }
        }
    }
    assert_eq!(dump(&a), dump(&b));
    assert!(
        a.model.templates.call_hits >= 150,
        "{}",
        a.model.templates.call_hits
    );
}

fn legacy_entry(
    wb: &mut Workbook,
    addr: CellAddr,
    text: &str,
) -> Result<xlcalc_model::workbook::RecalcReport, xlcalc_model::workbook::EditError> {
    if !text.starts_with('=') && wb.is_formula_entry(text) {
        return Ok(wb.set_value(addr, xlcalc_core::Value::from(text)));
    }
    wb.set_legacy_input(addr, text)
}

fn distinct_trees(
    w: &Workbook,
    sheet: xlcalc_core::address::SheetId,
    col: u32,
    rows: std::ops::Range<u32>,
) -> usize {
    let mut seen = rustc_hash::FxHashSet::default();
    for r in rows {
        let fid = w.model.formula_at(CellAddr::new(sheet, r, col)).unwrap();
        seen.insert(std::sync::Arc::as_ptr(&w.model.formula(fid).formula) as usize);
    }
    seen.len()
}

#[test]
fn hidden_name_functions_share_one_tree_down_a_column() {
    let shapes = [
        "=IFERROR(FIND(\"1\",C{r}),0)+SEARCH(\"K\",C{r})",
        "=TEXTBEFORE(C{r},\"k\")",
        "=XLOOKUP(C{r},$C$1:$C$9,$A$1:$A$9)",
        "=DAYS(A{r},$A$1)+WEEKDAY(A{r})",
    ];
    let mut w = Workbook::new();
    let s = w.model.sheet_at(0).id;
    for r in 0..40u32 {
        w.set_input(CellAddr::new(s, r, 0), &(r + 1).to_string())
            .unwrap();
        w.set_input(CellAddr::new(s, r, 2), &format!("k{r}1"))
            .unwrap();
    }
    for (i, shape) in shapes.iter().enumerate() {
        let col = 4 + 3 * i as u32;
        for r in 0..20u32 {
            let t = shape.replace("{r}", &(r + 1).to_string());
            w.set_input(CellAddr::new(s, r, col), &t).unwrap();
        }
        let epoch = w.model.names.epoch();

        w.fill(s, Rect::new(0, col, 0, col), Rect::new(1, col, 19, col))
            .unwrap();

        w.copy_range(s, Rect::new(0, col, 19, col), CellAddr::new(s, 0, col + 1))
            .unwrap();
        for r in 0..20u32 {
            let t = shape.replace("{r}", &(r + 1).to_string());
            w.set_input(CellAddr::new(s, r, col + 2), &t).unwrap();
        }
        assert_eq!(w.model.names.epoch(), epoch, "{shape}");
        for c in col..col + 3 {
            let n = distinct_trees(&w, s, c, 1..20);
            assert_eq!(n, 1, "{shape} column {c}: {n} trees");
        }
    }
}
