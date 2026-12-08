use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;

fn a(s: SheetId, r: u32, c: u32) -> CellAddr {
    CellAddr::new(s, r, c)
}

fn saved_parts(wb: &Workbook) -> Vec<(String, Vec<u8>)> {
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &Default::default(),
    )
    .unwrap();
    let mut zip = zip::ZipArchive::new(std::io::Cursor::new(saved.bytes)).unwrap();
    let mut out = Vec::new();
    for i in 0..zip.len() {
        let mut f = zip.by_index(i).unwrap();
        let name = f.name().unwrap().to_string();
        if name == "xl/workbook.xml" || name.starts_with("xl/worksheets/") {
            let mut b = Vec::new();
            std::io::Read::read_to_end(&mut f, &mut b).unwrap();
            out.push((name, b));
        }
    }
    out
}

fn state(wb: &Workbook) -> (Vec<String>, Vec<String>) {
    let m = wb.model();
    let mut cells = Vec::new();
    for fid in m.formula_ids() {
        let f = m.formula(fid);
        let text = wb.book().cell_text(fid).to_string();
        let fresh = m.print_node(None, &f.formula.root, f.addr);
        assert_eq!(
            text, fresh,
            "{:?}: kept text is not the fresh print",
            f.addr
        );
        let find = wb.book().legacy_formula_text(f.addr).unwrap_or_default();
        let value = wb.book().value(f.addr);
        cells.push(format!("{:?} {text} | {find} | {value:?}", f.addr));
    }
    let names = m
        .names
        .iter()
        .map(|d| format!("{} {:?} {}", d.name, d.scope, d.refers_to))
        .collect();
    (cells, names)
}

#[test]
fn rename_series_keeps_texts_fresh() {
    let mut wb = Workbook::new();
    let s1 = wb.model().sheets().next().map(|s| s.id).unwrap();
    let data = wb.add_sheet("Data").unwrap();
    let my = wb.add_sheet("My Sheet").unwrap();
    let obr = wb.add_sheet("O'Brien").unwrap();
    let last = wb.add_sheet("Sheet3").unwrap();
    for (i, s) in [data, my, obr, last].into_iter().enumerate() {
        for r in 0..4 {
            wb.set_value(a(s, r, 0), Value::Number((r + 10 * i as u32) as f64));
        }
    }
    wb.define_name("GlobalData", "=Data!$A$1", None).unwrap();
    wb.define_name("LocalName", "='O''Brien'!$A$2", Some(s1))
        .unwrap();
    wb.define_name("Span3D", "=SUM(Data:Sheet3!$A$3)", None)
        .unwrap();
    wb.set_value(a(my, 10, 0), Value::Text("x".into()));
    wb.set_value(a(my, 11, 0), Value::Number(5.0));
    wb.add_table("Tbl", my, Rect::new(10, 0, 11, 0)).unwrap();
    let formulas = [
        "=A1+1",
        "=Data!A1*2",
        "='My Sheet'!A2+Data!A3",
        "='O''Brien'!A1",
        "=SUM(Data:Sheet3!A1)",
        "=SUM('My Sheet:Sheet3'!A1:A2)",
        "=FORMULATEXT(A2)",
        "=FORMULATEXT(A5)",
        "=CELL(\"address\",Data!A1)",
        "=GlobalData+LocalName",
        "=SUM(Tbl[x])",
        "=Sheet3!A1&\"Data!A1\"",
    ];
    for (r, f) in formulas.iter().enumerate() {
        wb.set_formula(a(s1, r as u32, 0), f).unwrap();
    }
    wb.set_formula(a(s1, 20, 3), "=FORMULATEXT(A3)").unwrap();
    wb.set_formula(a(data, 6, 1), "=Sheet1!A1+'My Sheet'!A1")
        .unwrap();
    wb.full_recalc();

    let renames: [(SheetId, &str); 9] = [
        (data, "New Data"),
        (my, "Plain"),
        (obr, "Obrien"),
        (data, "Data2"),
        (last, "x.y"),
        (obr, "It's"),
        (data, "DATA2"),
        (last, "R1C1"),
        (my, "TRUE"),
    ];
    let mut prints = Vec::new();
    for (id, name) in renames {
        wb.rename_sheet(id, name).unwrap();
        let (cells, names) = state(&wb);
        let ft = wb.book().value(a(s1, 6, 0));
        let target = wb
            .book()
            .cell_text(wb.model().formula_at(a(s1, 1, 0)).unwrap());
        assert_eq!(
            format!("{ft:?}"),
            format!("{:?}", Value::Text(format!("={target}").into())),
            "after {name}"
        );
        use std::hash::{Hash, Hasher};
        let mut h = std::collections::hash_map::DefaultHasher::new();
        (cells, names, saved_parts(&wb)).hash(&mut h);
        prints.push(format!("{name}:{:x}", h.finish()));
    }
    eprintln!("RENAME_FP {}", prints.join(" "));
}
