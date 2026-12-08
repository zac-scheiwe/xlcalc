use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;
use xlcalc_model::drawing::{BagVal, Chart, Part};

use crate::chart_text::{link_text, name_link};
use crate::charts::{external_text, part_text, HideView};

#[derive(Clone, Debug)]
pub(crate) struct Carried {
    printed: Option<String>,

    local: Option<String>,

    cache: Vec<Option<BagVal>>,

    text: bool,
}

fn values_of(
    hv: &HideView,
    wb: xlcalc_calc::host::BookRef<'_>,
    p: &Part,
    visible_only: bool,
) -> Vec<Option<BagVal>> {
    let Part::Refs(areas) = &*wb.resolve_part(p) else {
        return Vec::new();
    };
    let mut out = Vec::new();
    for &(s, r) in areas {
        for row in r.r0..=r.r1 {
            for col in r.c0..=r.c1 {
                if !(visible_only && (hv.row(s, row) || hv.col(s, col))) {
                    out.push(match wb.value(CellAddr::new(s, row, col)) {
                        Value::Number(x) => Some(BagVal::D(x)),
                        Value::Text(t) => Some(BagVal::S(t.to_string())),
                        Value::Bool(b) => Some(BagVal::B(b)),
                        _ => None,
                    });
                }
            }
        }
    }
    out
}

pub(crate) fn take_links(
    grid: crate::addr::Grid,
    wb: xlcalc_calc::host::BookRef<'_>,
    book: &str,
    chart: &mut Chart,
) -> Vec<Carried> {
    chart.carry_label_cells(None);
    let source = chart.clone();
    let hv = HideView::new(wb, &source);
    let carried = |p: &Part, text: bool| Carried {
        printed: external_text(grid, wb, p, book),
        local: match p {
            Part::Name(n) if n.scope.is_some() => part_text(grid, wb, p, false),
            _ => None,
        },
        cache: if text {
            vec![Some(BagVal::S(link_text(wb, p)))]
        } else {
            values_of(&hv, wb, p, source.visible_only)
        },
        text,
    };
    let (series, texts) = chart.parts_split_mut();
    let mut out: Vec<Carried> = series.iter().map(|p| carried(p, false)).collect();
    out.extend(texts.iter().map(|p| carried(p, true)));
    out
}

pub(crate) fn put_links(
    dst: xlcalc_calc::host::BookRef<'_>,
    home: SheetId,
    chart: &mut Chart,
    links: Vec<Carried>,
) {
    chart.source = None;
    chart.pivot = None;
    let (mut parts, texts) = chart.parts_split_mut();
    parts.extend(texts);
    for (part, link) in parts.into_iter().zip(links) {
        let Some(printed) = link.printed else {
            continue;
        };
        *part = match &link.local {
            Some(own) => match name_link(dst, home, own) {
                Some(n) => Part::Name(n),
                None if link.text => Part::External(String::new(), link.cache),
                None => Part::External(printed, link.cache),
            },
            None => Part::External(printed, link.cache),
        };
    }
}

pub(crate) fn copy_with_sheet(
    grid: crate::addr::Grid,
    wb: xlcalc_calc::host::BookRef<'_>,
    book: &str,
    chart: &mut Chart,
    (from, to): (SheetId, SheetId),
) {
    let mut source = chart.clone();
    let links = take_links(grid, wb, book, &mut chart.clone());
    chart.carry_label_cells(Some((from, to)));
    let (mut parts, texts) = chart.parts_split_mut();
    let series = parts.len();
    parts.extend(texts);
    let (mut before, texts) = source.parts_split_mut();
    before.extend(texts);
    for (k, ((part, was), link)) in parts.into_iter().zip(before).zip(links).enumerate() {
        match was {
            Part::Name(n) if n.scope == Some(from) => {
                *part = if k < series {
                    let mut n = n.clone();
                    n.scope = Some(to);
                    Part::Name(n)
                } else {
                    Part::External(String::new(), link.cache)
                };
            }
            _ => match &*wb.resolve_part(was) {
                Part::Refs(v) if v.iter().all(|e| e.0 == from) => {
                    *part = Part::Refs(v.iter().map(|&(_, r)| (to, r)).collect());
                }
                _ => {
                    if let Some(printed) = link.printed {
                        *part = Part::External(printed, link.cache);
                    }
                }
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::chart_text::{link_formula, parse_link};
    use xlcalc::Workbook;
    use xlcalc_core::address::Rect;

    fn source(grid: crate::addr::Grid) -> (Workbook, SheetId, Chart) {
        let mut wb = Workbook::empty();
        let s = wb.add_sheet("Sheet1").unwrap();
        for (r, v) in [(0, "Hello"), (1, "Local")] {
            wb.set_value(CellAddr::new(s, r, 3), Value::Text(v.into()));
        }
        wb.define_name("Nm", "=Sheet1!$D$1", None).unwrap();
        wb.define_name("Loc", "=Sheet1!$D$2", Some(s)).unwrap();
        let mut c = Chart::new();
        c.title_ref = parse_link(grid, wb.book(), s, "Book1!Nm");
        c.axes[1].title_ref = parse_link(grid, wb.book(), s, "Sheet1!Loc");
        (wb, s, c)
    }

    fn shown(
        grid: crate::addr::Grid,
        wb: xlcalc_calc::host::BookRef<'_>,
        p: Option<&Part>,
    ) -> (String, String) {
        let p = p.unwrap();
        (link_formula(grid, wb, p, false).unwrap(), link_text(wb, p))
    }

    #[test]
    fn pasted_into_another_book() {
        let grid = crate::addr::Grid::default();
        let (wb, _, mut c) = source(grid);
        let links = take_links(grid, wb.book(), "s.xlsx", &mut c);
        let mut dst = Workbook::empty();
        let home = dst.add_sheet("Sheet1").unwrap();
        put_links(dst.book(), home, &mut c, links);
        assert_eq!(
            shown(grid, dst.book(), c.title_ref.as_ref()),
            ("=s.xlsx!Nm".into(), "Hello".into())
        );
        assert_eq!(
            shown(grid, dst.book(), c.axes[1].title_ref.as_ref()),
            ("=".into(), "Local".into())
        );
    }

    #[test]
    fn copied_with_its_sheet() {
        let grid = crate::addr::Grid::default();
        let (wb, s, mut c) = source(grid);
        let (mut dst, mut to) = (Workbook::empty(), s);
        for name in ["Other", "Sheet1"] {
            to = dst.add_sheet(name).unwrap();
        }
        copy_with_sheet(grid, wb.book(), "s.xlsx", &mut c, (s, to));
        let cell = Part::Refs(vec![(to, Rect::new(0, 3, 0, 3))]);
        assert_eq!(c.title_ref, Some(cell));
        assert_eq!(
            shown(grid, dst.book(), c.axes[1].title_ref.as_ref()),
            ("=".into(), "Local".into())
        );
    }
}
