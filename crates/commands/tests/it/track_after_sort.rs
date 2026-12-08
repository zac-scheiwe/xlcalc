use xlcalc::edit::sort::sort_range;
use xlcalc::edit::{sort::SortKey, sort::SortSpec};
use xlcalc::Workbook;
use xlcalc_core::address::Rect;
use xlcalc_core::address::{parse_a1_rect, CellAddr};
use xlcalc_core::Value;

const HELD: [&str; 6] = ["B5:C7", "F2", "E10:F12", "A1:A3", "H3:J5", "B15:F16"];

fn a1(s: &str) -> Rect {
    parse_a1_rect(s).unwrap()
}

#[test]
fn held_ranges_do_not_move_with_a_sort() {
    for (label, range) in [
        ("probe49 sort_covering", "B4:C9"),
        ("probe50 sort_exact", "B5:C7"),
        ("probe51 sort_partial_cols", "B5:B7"),
    ] {
        let mut wb = Workbook::new();
        wb.add_sheet("Dest").unwrap();
        let sheet = wb.add_sheet("probe").unwrap();
        for (i, v) in [
            4.0, 40.0, 9.0, 90.0, 2.0, 20.0, 7.0, 70.0, 1.0, 10.0, 5.0, 50.0,
        ]
        .into_iter()
        .enumerate()
        {
            let addr = CellAddr::new(sheet, 3 + i as u32 / 2, 1 + i as u32 % 2);
            wb.set_value(addr, Value::Number(v));
        }
        let ids = HELD.map(|h| wb.doc_mut().track(sheet, a1(h)));
        let spec = SortSpec {
            keys: vec![SortKey {
                index: 0,
                descending: true,
                color: None,
            }],
            ..SortSpec::default()
        };
        drop(sort_range(&mut wb, sheet, a1(range), &spec).unwrap());
        for (id, held) in ids.into_iter().zip(HELD) {
            let got = wb.doc().tracked(id).map(|(s, r)| {
                assert_eq!(s, sheet, "{label}: {held} sheet");
                r.a1()
            });
            assert_eq!(got.as_deref(), Some(held), "{label}: {held}");
        }
    }
}
