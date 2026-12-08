use std::fmt::Write as _;
use std::io::{Read, Write};

use xlcalc_core::address::CellAddr;

fn base() -> Vec<u8> {
    let mut wb = xlcalc::Workbook::empty();
    wb.add_sheet("Sheet1").unwrap();
    wb.add_sheet("Other").unwrap();
    let out = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &Default::default(),
    )
    .unwrap()
    .bytes;
    out
}

fn with_sheet(bytes: &[u8], rows: &str) -> Vec<u8> {
    let mut z = zip::ZipArchive::new(std::io::Cursor::new(bytes)).unwrap();
    let mut out = zip::ZipWriter::new(std::io::Cursor::new(Vec::new()));
    for i in 0..z.len() {
        let mut f = z.by_index(i).unwrap();
        let name = f.name().unwrap().to_string();
        let mut b = Vec::new();
        f.read_to_end(&mut b).unwrap();
        if name == "xl/worksheets/sheet1.xml" {
            let s = String::from_utf8(b).unwrap();
            let a = s.find("<sheetData").unwrap();
            let e = s
                .find("</sheetData>")
                .map(|e| e + 12)
                .unwrap_or_else(|| s[a..].find("/>").unwrap() + a + 2);
            b = format!("{}<sheetData>{rows}</sheetData>{}", &s[..a], &s[e..]).into_bytes();
        }
        out.start_file(name, zip::write::SimpleFileOptions::default())
            .unwrap();
        out.write_all(&b).unwrap();
    }
    out.finish().unwrap().into_inner()
}

fn sheet_rows() -> String {
    let mut s = String::new();

    for r in 1..=40u32 {
        let _ = write!(s, "<row r=\"{r}\">");
        if (6..=9).contains(&r) {
            let _ = write!(s, "<c r=\"A{r}\"><f t=\"shared\" si=\"3\"/><v>6</v></c>");
        } else {
            let _ = write!(s, "<c r=\"A{r}\"><v>{}</v></c>", r * 3);
        }
        let _ = write!(s, "<c r=\"B{r}\"><v>{}.5</v></c>", r);
        let _ = write!(s, "<c r=\"C{r}\" t=\"str\"><v>t{r}</v></c>");
        if r % 7 == 0 {
            let _ = write!(s, "<c r=\"D{r}\" t=\"b\"><v>1</v></c>");
        } else if r % 11 == 0 {
            let _ = write!(s, "<c r=\"D{r}\" t=\"e\"><v>#N/A</v></c>");
        }

        if r == 1 {
            let _ = write!(
                s,
                "<c r=\"E1\"><f t=\"shared\" ref=\"E1:E40\" si=\"0\">A1*2+$B$1</f><v>1</v></c>"
            );
        } else {
            let _ = write!(s, "<c r=\"E{r}\"><f t=\"shared\" si=\"0\"/><v>2</v></c>");
        }

        if r == 2 {
            let _ = write!(
                s,
                "<c r=\"F2\"><f t=\"shared\" ref=\"F2:F40\" si=\"1\">SUM($A$1:A2)+ROUND(B$1,1)</f><v>3</v></c>"
            );
            let _ = write!(
                s,
                "<c r=\"G2\"><f t=\"shared\" ref=\"G2:G40\" si=\"2\">Other!A1+A2</f><v>4</v></c>"
            );
        } else if r > 2 {
            let _ = write!(s, "<c r=\"F{r}\"><f t=\"shared\" si=\"1\"/><v>3</v></c>");
            let _ = write!(s, "<c r=\"G{r}\"><f t=\"shared\" si=\"2\"/><v>4</v></c>");
        }

        let _ = write!(s, "<c r=\"H{r}\"><f>A{r}+B{r}</f><v>5</v></c>");
        let _ = write!(s, "<c r=\"I{r}\"><f>a{r} + 1.50</f><v>5</v></c>");

        if r == 5 {
            let _ = write!(
                s,
                "<c r=\"J5\"><f t=\"shared\" ref=\"A6:J9\" si=\"3\">A1+B1</f><v>6</v></c>"
            );
        }
        let _ = write!(
            s,
            "<c r=\"K{r}\"><f>IF(A{r}>10,\"big\",\"small\")</f><v>x</v></c>"
        );
        let _ = write!(s, "<c r=\"L{r}\"><f>R1C1+A{r}</f><v>7</v></c>");
        s.push_str("</row>");
    }
    s
}

fn dump(wb: &xlcalc::Workbook) -> String {
    let mut out = String::new();
    for sh in wb.model().sheets() {
        let used = wb
            .model()
            .used_range(sh.id)
            .unwrap_or(xlcalc_core::address::Rect::new(0, 0, 0, 0));
        for r in used.r0..=used.r1 {
            for c in used.c0..=used.c1 {
                let a = CellAddr::new(sh.id, r, c);
                let _ = writeln!(
                    out,
                    "{} {:?} {:?} {:?} {:?}",
                    a.a1(),
                    wb.book().value(a),
                    wb.book().formula_text(a),
                    wb.book().legacy_formula_text(a),
                    wb.model().number_format(a)
                );
            }
        }
    }
    let _ = writeln!(out, "chain {}", wb.debug_chain_keys());

    for line in wb.debug_formula_state().lines() {
        let kept: Vec<&str> = line
            .split(' ')
            .filter(|w| !w.starts_with("tree="))
            .collect();
        let _ = writeln!(out, "{}", kept.join(" "));
    }
    let _ = writeln!(out, "notices {:?}", wb.notices());
    out
}

fn load(bytes: &[u8], text_path: bool) -> (String, Vec<String>) {
    let opts = xlcalc_xlsx::ReadOptions {
        no_shared: text_path,
        ..Default::default()
    };
    let mut imp = crate::common::import_with(bytes.to_vec(), &opts).unwrap();
    let mut s = dump(&imp.workbook);
    imp.workbook.full_recalc();
    s.push_str("after full_recalc\n");
    s.push_str(&dump(&imp.workbook));

    let a = CellAddr::new(imp.workbook.model().sheets().next().unwrap().id, 2, 4);
    let _ = imp.workbook.set_input(a, "=A3*5");
    s.push_str(&dump(&imp.workbook));
    (s, imp.warnings)
}

#[test]
fn shapes_and_shared_members_load_as_their_text_does() {
    let file = with_sheet(&base(), &sheet_rows());
    let (text, wt) = load(&file, true);
    let (fast, wf) = load(&file, false);
    assert_eq!(wt, wf);
    let (a, b): (Vec<&str>, Vec<&str>) = (text.lines().collect(), fast.lines().collect());
    assert_eq!(a.len(), b.len());
    for (i, (x, y)) in a.iter().zip(&b).enumerate() {
        assert_eq!(x, y, "line {i}");
    }

    assert!(text.contains("A1*2+$B$1"), "{text}");
}
