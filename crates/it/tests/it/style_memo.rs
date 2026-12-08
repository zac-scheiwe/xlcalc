use std::sync::Arc;
use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::style::{CellColor, Pattern, Style};

struct Rng(u64);
impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    fn below(&mut self, n: u64) -> u32 {
        (self.next() % n) as u32
    }
}

const FORMATS: [&str; 5] = ["0.00", "#,##0", "yyyy-mm-dd", "0%", "@"];

fn change(kind: u32, arg: u32) -> Arc<dyn Fn(&Style) -> Style> {
    match kind {
        0 => {
            let fmt: Arc<str> = Arc::from(FORMATS[arg as usize % FORMATS.len()]);
            Arc::new(move |s: &Style| s.with_number_format(&fmt))
        }
        1 => Arc::new(move |s: &Style| {
            let mut s = s.clone();
            s.font.bold = arg.is_multiple_of(2);
            s
        }),
        2 => Arc::new(move |s: &Style| {
            let mut s = s.clone();
            s.fill.pattern = Pattern::Solid;
            s.fill.color = CellColor::Rgb(0xff0000 + arg % 3);
            s
        }),
        _ => Arc::new(|_: &Style| Style::default()),
    }
}

enum Op {
    Plain(Rect, Arc<dyn Fn(&Style) -> Style>),

    Line(Rect, Arc<dyn Fn(&Style) -> Style>),
    Merge(Rect),
}

fn ops(seed: u64) -> Vec<Op> {
    let mut g = Rng(seed);
    let mut out = Vec::new();
    for _ in 0..40 {
        let f = change(g.below(4), g.below(6));
        let (r0, c0) = (g.below(30), g.below(12));
        let (r1, c1) = (r0 + g.below(12), c0 + g.below(6));
        match g.below(10) {
            0 => out.push(Op::Line(Rect::new(r0, 0, r1, MAX_COLS - 1), f)),
            1 => out.push(Op::Line(Rect::new(0, c0, MAX_ROWS - 1, c1), f)),
            2 => out.push(Op::Merge(Rect::new(r0, c0, r0 + 1, c0 + 2))),
            _ => out.push(Op::Plain(Rect::new(r0, c0, r1, c1), f)),
        }
    }
    out
}

fn run(seed: u64, whole: bool) -> (Workbook, SheetId) {
    let mut wb = Workbook::new();
    let first = wb.model().sheets().next().map(|s| s.id);
    let s = first.unwrap_or_else(|| wb.add_sheet("Sheet1").unwrap());
    for op in ops(seed) {
        match op {
            Op::Plain(rect, f) if whole => wb.set_style_with(s, rect, &*f),
            Op::Plain(rect, f) => {
                for r in rect.r0..=rect.r1 {
                    for c in rect.c0..=rect.c1 {
                        wb.set_style_with(s, Rect::cell(r, c), &*f);
                    }
                }
            }
            Op::Line(rect, f) => wb.set_style_with(s, rect, &*f),
            Op::Merge(rect) => {
                let _ = wb.merge_cells(s, rect, false);
            }
        }
    }
    (wb, s)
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
        if name == "xl/styles.xml" || name.starts_with("xl/worksheets/") {
            let mut b = Vec::new();
            std::io::Read::read_to_end(&mut f, &mut b).unwrap();
            out.push((name, b));
        }
    }
    out
}

#[test]
fn range_style_change_matches_cell_by_cell() {
    for seed in 1..=12u64 {
        let seed = seed.wrapping_mul(0x9e37_79b9_7f4a_7c15);
        let (a, sa) = run(seed, true);
        let (b, sb) = run(seed, false);
        for r in 0..45 {
            for c in 0..20 {
                let (ca, cb) = (CellAddr::new(sa, r, c), CellAddr::new(sb, r, c));
                assert_eq!(
                    a.model().cellfmt.get(ca),
                    b.model().cellfmt.get(cb),
                    "seed {seed} cell ({r},{c}) own/line style"
                );
                assert_eq!(a.model().cell_style(ca), b.model().cell_style(cb));
            }
        }
        let order = |wb: &Workbook| {
            (0..wb.model().cellfmt.xf_order.len())
                .map(|i| (*wb.model().cellfmt.xf_order[i]).clone())
                .collect::<Vec<_>>()
        };
        assert_eq!(order(&a), order(&b), "seed {seed} style table order");
        assert_eq!(saved_parts(&a), saved_parts(&b), "seed {seed} saved parts");
    }
}
