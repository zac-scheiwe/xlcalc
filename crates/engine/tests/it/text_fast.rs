use xlcalc::Workbook;
use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;

#[test]
fn simple_text_paths_match_the_general_path() {
    let mut wb = Workbook::new();
    let s = wb.model().sheet_at(0).id;
    let texts = [
        "",
        "a,b,c",
        "abc",
        ",",
        ",,",
        "a,,b,",
        "k123|45",
        "héllo,wörld",
        "日本,語",
        "aaa",
        "a\u{1F600},b",
        "x--y--z",
        "---",
        "TeXt",
        "no delimiter here",
    ];
    let delims = [
        ",",
        "--",
        "|",
        "a",
        "aa",
        "é",
        "\u{1F600}",
        "",
        "-",
        "x--",
        "T",
        "t",
    ];
    let mut r = 0;
    for t in texts {
        for d in delims {
            let at = |c| CellAddr::new(s, r, c);
            wb.set_value(at(0), Value::from(t));
            wb.set_value(at(1), Value::from(d));
            let pairs = [
                ("TEXTBEFORE(A{r},B{r})", "TEXTBEFORE(A{r},B{r},,0)"),
                ("TEXTAFTER(A{r},B{r})", "TEXTAFTER(A{r},B{r},,0)"),
                (
                    "TEXTJOIN(\"#\",,TEXTSPLIT(A{r},B{r}))",
                    "TEXTJOIN(\"#\",,TEXTSPLIT(A{r},B{r},,FALSE))",
                ),
                (
                    "COLUMNS(TEXTSPLIT(A{r},B{r}))",
                    "COLUMNS(TEXTSPLIT(A{r},B{r},,FALSE))",
                ),
                (
                    "TEXTBEFORE(\"x\"&A{r},B{r})",
                    "TEXTBEFORE(\"x\"&A{r},B{r},,0)",
                ),
            ];
            for (i, (f, g)) in pairs.iter().enumerate() {
                let row = r + 1;
                let f = format!("={}", f.replace("{r}", &row.to_string()));
                let g = format!("={}", g.replace("{r}", &row.to_string()));
                wb.set_formula(at(2 + 2 * i as u32), &f).unwrap();
                wb.set_formula(at(3 + 2 * i as u32), &g).unwrap();
            }
            r += 1;
        }
    }
    wb.recalc();
    for row in 0..r {
        for i in 0..5 {
            let a = wb.book().value(CellAddr::new(s, row, 2 + 2 * i));
            let b = wb.book().value(CellAddr::new(s, row, 3 + 2 * i));
            assert_eq!(format!("{a:?}"), format!("{b:?}"), "row {row} pair {i}");
        }
    }
}
