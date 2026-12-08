use crate::common::import_bytes;
use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::Value;
use xlcalc_model::workbook::pivot_data::{
    DataField, Form, Func, Orient, PivotCache, PivotLayout, PivotTable,
};
use xlcalc_xlsx::{check_package, save, xlsx_to_xlsb, SaveOptions};

fn build() -> Workbook {
    let mut wb = Workbook::new();
    let s = wb.model().active_sheet();
    let rows = ["k", "a", "b", "a", "c", "b"];
    for (r, k) in rows.iter().enumerate() {
        let r = r as u32;
        wb.set_value(CellAddr::new(s, r, 0), Value::text(*k));
        wb.set_value(
            CellAddr::new(s, r, 1),
            if r == 0 {
                Value::text("v")
            } else {
                Value::Number(r as f64)
            },
        );
    }
    wb.add_table("Data", s, Rect::new(0, 0, 5, 1)).unwrap();
    let c = xlcalc_commands::slicer::slicer_cache_add(&mut wb, "Data", "k", false).unwrap();
    let i = xlcalc_commands::slicer::slicer_add(
        &mut wb,
        c,
        s,
        Some("S1"),
        Some("Cap"),
        [10.0, 300.0, 100.0, 150.0],
    );
    assert_eq!(i, Ok(0));
    let first = &mut wb.doc_mut().slicer_cache_mut(c).unwrap().slicers[0];
    first.columns = 2;
    first.position_locked = true;
    let shape = first.shape;
    wb.doc_mut().drawing_mut(s).get_mut(shape).unwrap().locked = false;
    xlcalc_commands::slicer::slicer_select(&mut wb, c, "b", false).unwrap();

    let s2 = wb.add_sheet("Sheet2").unwrap();
    let cache = PivotCache::read(wb.model(), "Sheet1!R1C1:R6C2", s, Rect::new(0, 0, 5, 1)).unwrap();
    wb.doc_mut().pivots.caches.push(cache);
    let mut t = PivotTable::create("PT1", 0, 2);
    t.set_orient(0, Orient::Row);
    t.data.push(DataField {
        src: 1,
        caption: "Sum of v".into(),
        func: Func::Sum,
        numfmt: None,
        show: Default::default(),
    });
    t.form = Form::Compact;
    wb.pivot_add(t, PivotLayout::at(s2, 2, 0));
    xlcalc_commands::pivot::pivot_update(&mut wb, 0).unwrap();
    let c2 = xlcalc_commands::slicer::slicer_cache_add(&mut wb, "PT1", "k", true).unwrap();
    xlcalc_commands::slicer::slicer_add(
        &mut wb,
        c2,
        s2,
        Some("S2"),
        None,
        [10.0, 300.0, 100.0, 150.0],
    )
    .unwrap();
    xlcalc_commands::slicer::slicer_select(&mut wb, c2, "a", false).unwrap();

    let s3 = wb.add_sheet("Dates").unwrap();
    for (r, d) in [44927.0, 44958.0, 45000.0, 45200.0].iter().enumerate() {
        let r = r as u32 + 1;
        wb.set_value(CellAddr::new(s3, r, 0), Value::Number(*d));
        wb.set_value(CellAddr::new(s3, r, 1), Value::Number(f64::from(r)));
    }
    wb.set_value(CellAddr::new(s3, 0, 0), Value::text("d"));
    wb.set_value(CellAddr::new(s3, 0, 1), Value::text("v"));
    let cache = PivotCache::read(wb.model(), "Dates!R1C1:R5C2", s3, Rect::new(0, 0, 4, 1)).unwrap();
    wb.doc_mut().pivots.caches.push(cache);
    for (n, row) in [("PT2", 2), ("PT3", 12)] {
        let mut t = PivotTable::create(n, 1, 2);
        t.set_orient(0, Orient::Row);
        t.data.push(DataField {
            src: 1,
            caption: "Sum of v".into(),
            func: Func::Sum,
            numfmt: None,
            show: Default::default(),
        });
        t.form = Form::Compact;
        let ti = wb.pivot_add(t, PivotLayout::at(s3, row, 3));
        xlcalc_commands::pivot::pivot_update(&mut wb, ti).unwrap();
    }
    let c3 = xlcalc_commands::slicer::timeline_cache_add(&mut wb, "PT2", "d").unwrap();
    xlcalc_commands::slicer::slicer_pivot_add(&mut wb, c3, "PT3").unwrap();
    xlcalc_commands::slicer::slicer_add(
        &mut wb,
        c3,
        s3,
        Some("TL1"),
        None,
        [10.0, 300.0, 262.5, 108.0],
    )
    .unwrap();
    wb.doc_mut().slicer_cache_mut(c3).unwrap().slicers[0]
        .tv
        .level = 1;
    xlcalc_commands::slicer::timeline_set(&mut wb, c3, Some(44950.0), Some(45100.0));
    wb
}

#[test]
fn round_trip() {
    let wb = build();
    let saved = save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &SaveOptions::default(),
    )
    .unwrap();
    assert!(saved.warnings.is_empty(), "{:?}", saved.warnings);
    let problems = check_package(&saved.bytes);
    assert!(problems.is_empty(), "{problems:#?}");
    if let Ok(p) = std::env::var("SLICER_OUT") {
        std::fs::write(p, &saved.bytes).unwrap();
    }
    let back = import_bytes(saved.bytes).unwrap();
    assert!(back.warnings.is_empty(), "{:?}", back.warnings);
    let mut a = wb.doc().slicer_caches().to_vec();
    let mut b = back.workbook.doc().slicer_caches().to_vec();
    a.sort_by(|x, y| x.name.cmp(&y.name));
    b.sort_by(|x, y| x.name.cmp(&y.name));
    assert_eq!(a.len(), 3);
    assert_eq!(b.len(), 3);
    for (x, y) in a.iter().zip(&b) {
        assert_eq!(
            (&x.name, &x.table, x.pivot, &x.field),
            (&y.name, &y.table, y.pivot, &y.field)
        );
        assert_eq!(x.off, y.off);
        assert_eq!(x.timeline, y.timeline);
        assert_eq!(x.pivots, y.pivots);
        assert_eq!(x.slicers.len(), y.slicers.len());
        for (p, q) in x.slicers.iter().zip(&y.slicers) {
            assert_eq!(
                (&p.name, &p.caption, p.columns),
                (&q.name, &q.caption, q.columns)
            );
            assert_eq!(p.style, q.style);
            assert_eq!(p.tv, q.tv);
            assert_eq!((p.row_h, p.position_locked), (q.row_h, q.position_locked));
        }
    }

    let s = back.workbook.model().sheets().next().unwrap().id;
    let sh = back.workbook.doc().drawing(s).unwrap();
    assert!(sh.shapes.iter().any(|x| x.name == "S1" && !x.locked));
    let d = back.workbook.model().sheets().nth(2).unwrap().id;
    let sh = back.workbook.doc().drawing(d).unwrap();
    assert!(sh
        .shapes
        .iter()
        .any(|x| x.name == "TL1" && x.kind == xlcalc_model::drawing::ShapeKind::Timeline));
}

#[test]
fn round_trip_xlsb() {
    let mut wb = build();
    let c = wb
        .doc()
        .slicer_caches()
        .iter()
        .position(|c| !c.pivot)
        .unwrap();
    let cache = wb.doc_mut().slicer_cache_mut(c).unwrap();
    (cache.sort, cache.cross, cache.custom_lists) = (3, 3, false);
    let first = &mut cache.slicers[0];
    first.header = false;
    first.style = "SlicerStyleDark2".into();
    let saved = save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &SaveOptions::default(),
    )
    .unwrap();
    let (bytes, _) = xlsx_to_xlsb(&saved.bytes).unwrap();
    if let Ok(p) = std::env::var("SLICER_XLSB_OUT") {
        std::fs::write(p, &bytes).unwrap();
    }
    let back = import_bytes(bytes).unwrap();
    let a = wb.doc().slicer_caches();
    let b = back.workbook.doc().slicer_caches();
    assert_eq!(a.len(), 3);
    assert_eq!(b.len(), 3, "{:?}", back.warnings);
    for x in a {
        let y = b.iter().find(|y| y.name == x.name).unwrap();
        assert_eq!(
            (&x.table, x.pivot, &x.field, &x.off, &x.pivots),
            (&y.table, y.pivot, &y.field, &y.off, &y.pivots)
        );
        assert_eq!(
            (x.sort, x.cross, x.custom_lists),
            (y.sort, y.cross, y.custom_lists)
        );
        assert_eq!(x.timeline, y.timeline);
        assert_eq!(x.slicers.len(), y.slicers.len());
        for (p, q) in x.slicers.iter().zip(&y.slicers) {
            assert_eq!(
                (&p.name, &p.caption, p.columns, &p.style, p.header, &p.tv),
                (&q.name, &q.caption, q.columns, &q.style, q.header, &q.tv)
            );
            assert_eq!((p.row_h, p.position_locked), (q.row_h, q.position_locked));
        }
    }
}
