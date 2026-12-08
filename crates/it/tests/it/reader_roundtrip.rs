#[test]
fn groups_are_written_as_group_shapes() {
    use xlcalc_model::drawing::ShapeKind;
    let mut wb = xlcalc::Workbook::empty();
    let s = wb.add_sheet("G").unwrap();
    let a = wb.add_shape(s, ShapeKind::Auto(1), "Rectangle", [10.0, 10.0, 50.0, 40.0]);
    let b = wb.add_shape(s, ShapeKind::Auto(9), "Oval", [100.0, 60.0, 50.0, 40.0]);
    wb.add_shape(s, ShapeKind::TextBox, "TextBox", [30.0, 120.0, 80.0, 30.0]);
    wb.group_shapes(s, &[a, b]).unwrap();
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let back = crate::common::import_bytes(saved.bytes).unwrap();
    let s2 = back.workbook.model().sheet_by_name("G").unwrap().id;

    let d = back.workbook.doc().drawing(s2).unwrap();
    assert_eq!(d.shapes.len(), 4);
    assert!(matches!(d.shapes[0].kind, ShapeKind::Group(_)));
    assert_eq!(d.shapes[1].parent, Some(d.shapes[0].id));
    assert_eq!(d.shapes[2].parent, Some(d.shapes[0].id));
    assert_eq!(d.shapes[3].kind, ShapeKind::TextBox);
    assert_eq!(d.shapes[3].parent, None);

    let id = d.shapes[2].id;
    let mut m = back.workbook;
    m.set_shape_rect(s2, id, (3_000_000, 1_000_000, 900_000, 400_000));
    let saved = xlcalc_xlsx::save(
        m.model(),
        &m.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let again = crate::common::import_bytes(saved.bytes).unwrap().workbook;
    let s3 = again.model().sheet_by_name("G").unwrap().id;
    let d3 = again.doc().drawing(s3).unwrap();
    assert_eq!(d3.shapes.len(), 4);
    assert_eq!(
        again.model().shape_rect_emu(s3, &d3.shapes[2].pos),
        (3_000_000, 1_000_000, 900_000, 400_000)
    );
}

#[test]
fn text_frame_round_trip() {
    use xlcalc_core::drawing_text::FontColor;
    use xlcalc_model::drawing::ShapeKind;
    let mut wb = xlcalc::Workbook::empty();
    let s = wb.add_sheet("T").unwrap();
    let a = wb.add_shape(s, ShapeKind::Auto(1), "Rectangle", [10.0, 10.0, 90.0, 40.0]);
    {
        let x = wb.doc_mut().drawing_mut(s).get_mut(a).unwrap();
        x.text = "one two\nthree".into();
        let tf = &mut x.props.tf;
        tf.fit(13);
        for c in &mut tf.chars[..3] {
            c.bold = true;
            c.color = FontColor::Rgb(255);
        }
        for c in &mut tf.chars[4..7] {
            c.size = 18.0;
            c.underline = 3;
            c.name = Some("Arial".into());
        }
        tf.align = 2;
        tf.anchor = 4;
        tf.anchor_ctr = true;
        tf.margins = [0.0, 2.0, 1.25, 20.0];
        tf.autosize = 2;
        tf.wrap = false;
        tf.orient = 5;
        tf.h_over = 0;
        tf.v_over = 2;
        tf.reading = 2;
    }
    let want = wb
        .doc()
        .drawing(s)
        .unwrap()
        .get(a)
        .unwrap()
        .props
        .tf
        .clone();
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let back = crate::common::import_bytes(saved.bytes).unwrap().workbook;
    let s2 = back.model().sheet_by_name("T").unwrap().id;
    let d = back.doc().drawing(s2).unwrap();
    assert_eq!(d.shapes[0].text, "one two\nthree");
    assert_eq!(d.shapes[0].props.tf, want);

    let mut again = back;
    let id = again.doc().drawing(s2).unwrap().shapes[0].id;
    again
        .doc_mut()
        .drawing_mut(s2)
        .get_mut(id)
        .unwrap()
        .props
        .tf
        .chars[5]
        .underline = 1;
    let saved = xlcalc_xlsx::save(
        again.model(),
        &again.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let back = crate::common::import_bytes(saved.bytes).unwrap().workbook;
    let d = back.doc().drawing(s2).unwrap();
    assert_eq!(d.shapes[0].props.tf.chars[5].underline, 1);
    assert_eq!(d.shapes[0].props.tf.chars[4].underline, 3);
}

#[test]
fn series_formatting_round_trip() {
    use xlcalc::Workbook;
    use xlcalc_core::address::{CellAddr, Rect};
    use xlcalc_model::drawing::{
        Chart, DataLabels, ErrorBars, Part, Series, SeriesFmt, ShapeKind, Trendline,
    };
    let mut wb = Workbook::empty();
    let s = wb.add_sheet("Data").unwrap();
    for i in 0..3u32 {
        wb.set_input(CellAddr::new(s, i, 0), &(i + 1).to_string())
            .unwrap();
    }
    let c = wb.add_shape(s, ShapeKind::Chart, "Chart", [200.0, 20.0, 300.0, 200.0]);
    let mk = |t: i32, fmt: SeriesFmt| Series {
        name: Part::Text("S".into()),
        x: Part::None,
        values: Part::Refs(vec![(s, Rect::new(0, 0, 2, 0))]),
        chart_type: t,
        axis_group: 1,
        fmt,
    };
    let fmt = SeriesFmt {
        marker_style: Some(8),
        marker_size: Some(9),
        marker_bg: Some(255),
        marker_fg: Some(-2),
        line_rgb: Some(0x00FF00),
        border_rgb: Some(0x00FF00),
        line_weight: Some(2.25),
        line_visible: Some(true),
        dash: Some(4),
        smooth: Some(true),
        labels: Some(DataLabels {
            position: Some(0),
            ..DataLabels::default()
        }),
        point_labels: vec![2],
        trends: vec![Trendline {
            kind: -4132,
            order: 2,
            period: 2,
            forward: 1.5,
            backward: 0.0,
            name: Some("T".into()),
            intercept: None,
            display_equation: true,
            display_r2: false,
        }],
        error_bars: Some(ErrorBars::default()),
        ..SeriesFmt::default()
    };
    let mut ch = Chart::new();
    ch.chart_type = 65;
    ch.series.push(mk(65, fmt.clone()));
    wb.doc_mut().drawing_mut(s).get_mut(c).unwrap().chart = Some(ch);
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let back = crate::common::import_bytes(saved.bytes).unwrap();
    let s2 = back.workbook.model().sheet_by_name("Data").unwrap().id;
    let got = &back.workbook.doc().drawing(s2).unwrap().shapes[0]
        .chart
        .as_ref()
        .unwrap()
        .series[0]
        .fmt;
    assert_eq!(got, &fmt);
}

#[test]
fn linked_pictures_keep_their_link() {
    use xlcalc_model::drawing::{Image, ShapeKind};
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../conformance/files/pics/a.png"
    )
    .replace('/', "\\");
    let png = include_bytes!("../../../../conformance/files/pics/a.png").to_vec();
    let mut wb = xlcalc::Workbook::empty();
    let s = wb.add_sheet("P").unwrap();
    for (i, embedded) in [false, true].into_iter().enumerate() {
        let id = wb.add_shape(
            s,
            ShapeKind::Picture,
            "Picture",
            [10.0 + 40.0 * i as f64, 20.0, 30.0, 15.0],
        );
        wb.doc_mut().drawing_mut(s).get_mut(id).unwrap().image = Some(Image {
            ext: "png".into(),
            bytes: png.clone(),
            linked: true,
            source: path.clone(),
            embedded,
        });
    }
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let pkg = xlcalc_xlsx::Package::read(&saved.bytes).unwrap();
    let rels = String::from_utf8(
        pkg.part("xl/drawings/_rels/drawing1.xml.rels")
            .unwrap()
            .to_vec(),
    )
    .unwrap();
    assert!(rels.contains("TargetMode=\"External\""), "{rels}");
    assert!(rels.contains("file:///"), "{rels}");
    assert!(pkg.part("xl/media/image1.png").is_some());
    assert!(pkg.part("xl/media/image2.png").is_none());
    let back = crate::common::import_bytes(saved.bytes).unwrap();
    let s2 = back.workbook.model().sheet_by_name("P").unwrap().id;
    let d = back.workbook.doc().drawing(s2).unwrap();
    let imgs: Vec<_> = d.shapes.iter().map(|x| x.image.clone().unwrap()).collect();
    assert!(imgs.iter().all(|i| i.linked && i.source == path));
    assert_eq!(
        imgs.iter().map(|i| i.embedded).collect::<Vec<_>>(),
        vec![false, true]
    );
    assert!(imgs.iter().all(|i| i.bytes == png));
}

#[test]
fn hidden_name_round_trip() {
    use xlcalc::Workbook;
    let mut wb = Workbook::empty();
    wb.add_sheet("Sheet1").unwrap();
    wb.define_name("hid", "=Sheet1!$B$2", None).unwrap();
    wb.names_edit(|e| e.set_visible("HID", None, false));
    wb.define_name("shown", "=Sheet1!$B$3", None).unwrap();
    let opts = xlcalc_xlsx::SaveOptions::default();
    let saved = xlcalc_xlsx::save(wb.model(), &wb.book().save_data(), None, &opts).unwrap();
    let back = crate::common::import_bytes(saved.bytes).unwrap().workbook;
    assert!(!back.model().names().is_visible("HID", None));
    assert!(back.model().names().is_visible("SHOWN", None));
}

#[test]
fn macro_sheet_round_trip() {
    use xlcalc::Workbook;
    use xlcalc_core::address::CellAddr;
    use xlcalc_model::workbook::SheetKind;
    let mut wb = Workbook::empty();
    wb.add_sheet("Sheet1").unwrap();
    let m = wb.add_macro_sheet_before("Macro1", false, None).unwrap();
    wb.set_formula(CellAddr::new(m, 0, 0), "=RETURN(7)")
        .unwrap();
    wb.set_formula(CellAddr::new(m, 1, 0), "=SET.VALUE(B1,5)")
        .unwrap();
    wb.define_name("go", "=Macro1!$A$1", None).unwrap();
    wb.names_edit(|e| e.set_macro_type("GO", None, Some(2)));
    wb.define_name("addm", "=Macro1!$A$1", None).unwrap();
    wb.names_edit(|e| e.set_macro_type("ADDM", None, Some(1)));
    wb.define_name("Auto_Open", "=Macro1!$A$1", None).unwrap();
    let opts = xlcalc_xlsx::SaveOptions {
        kind: Some(xlcalc_xlsx::FileKind::Xlsm),
        ..Default::default()
    };
    let saved = xlcalc_xlsx::save(wb.model(), &wb.book().save_data(), None, &opts).unwrap();

    let mut again = crate::common::import_bytes(saved.bytes).unwrap().workbook;
    let d = again.model().sheet_by_name("Macro1").unwrap().id;
    again.xlm_store(CellAddr::new(d, 0, 0), xlcalc_core::Value::Bool(true));
    let saved = xlcalc_xlsx::save(again.model(), &again.book().save_data(), None, &opts).unwrap();
    let direct = crate::common::import_bytes(saved.bytes.clone()).unwrap();
    assert!(matches!(
        direct.workbook.book().value(CellAddr::new(d, 0, 0)),
        xlcalc_core::Value::Bool(true)
    ));
    let (bin, warnings) = xlcalc_xlsx::xlsx_to_xlsb(&saved.bytes).unwrap();
    assert!(warnings.is_empty());
    let saved = crate::common::import_bytes(bin).unwrap();
    let back = saved;
    let w2 = &back.workbook;
    assert!(back.warnings.is_empty(), "{:?}", back.warnings);
    let s = w2.model().sheet_by_name("Macro1").unwrap();
    assert_eq!(s.kind, SheetKind::Macro);
    assert_eq!(
        w2.book().formula_text(CellAddr::new(s.id, 1, 0)).as_deref(),
        Some("=SET.VALUE(B1,5)")
    );
    assert!(matches!(
        w2.book().value(CellAddr::new(s.id, 0, 0)),
        xlcalc_core::Value::Bool(true)
    ));
    assert_eq!(w2.model().names().macro_type("GO", None), Some(2));
    assert_eq!(w2.model().names().macro_type("ADDM", None), Some(1));
    assert!(w2.model().names().iter().any(|n| n.name == "Auto_Open"));
}

#[test]
fn sparklines_round_trip() {
    use xlcalc_model::sparkline::{SparkGroup, Sparkline};
    let mut wb = xlcalc::Workbook::empty();
    let s = wb.add_sheet("S p").unwrap();
    let d = wb.add_sheet("D").unwrap();
    let id = wb.doc_mut().next_spark_id();
    let mut g = SparkGroup::new(id, 2, true);
    g.line_weight = 1.5;
    g.blanks = 2;
    g.points[2].visible = true;
    g.points[2].color = 255;
    g.min_type = 3;
    g.min_value = 2.0;
    g.series_color = 0x00FF00;
    for i in 0..2 {
        g.lines.push(Sparkline {
            row: i,
            col: 5,
            src_sheet: d,
            src: xlcalc_core::address::Rect::new(i, 0, i, 2),
        });
    }
    wb.doc_mut().spark_groups_mut(s).push(g.clone());
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let back = crate::common::import_bytes(saved.bytes).unwrap();
    let s2 = back.workbook.model().sheet_by_name("S p").unwrap().id;
    let got = back.workbook.doc().spark_groups(s2);
    assert_eq!(got.len(), 1);
    let d2 = back.workbook.model().sheet_by_name("D").unwrap().id;
    let mut want = g;
    want.id = got[0].id;
    for l in &mut want.lines {
        l.src_sheet = d2;
    }
    assert_eq!(got[0], want);
}

#[test]
fn shapes_and_charts_round_trip() {
    use xlcalc::Workbook;
    use xlcalc_core::address::{CellAddr, Rect};
    use xlcalc_model::drawing::{Chart, Part, Series, ShapeKind};
    let mut wb = Workbook::empty();
    let s = wb.add_sheet("Data").unwrap();
    for (i, v) in ["1", "2", "3"].iter().enumerate() {
        wb.set_input(CellAddr::new(s, i as u32, 0), v).unwrap();
    }
    let a = wb.add_shape(s, ShapeKind::Auto(9), "Oval", [10.0, 20.0, 100.0, 50.0]);
    wb.doc_mut().drawing_mut(s).get_mut(a).unwrap().text = "hi".into();
    let c = wb.add_shape(s, ShapeKind::Chart, "Chart", [200.0, 20.0, 300.0, 200.0]);
    let mut ch = Chart::new();
    ch.chart_type = 51;
    ch.has_title = true;
    ch.title = "T".into();
    ch.bag.insert(
        xlcalc_model::drawing::TITLE_TYPED.into(),
        xlcalc_model::drawing::BagVal::I(1),
    );
    ch.series.push(Series {
        name: Part::Text("S1".into()),
        x: Part::None,
        values: Part::Refs(vec![(s, Rect::new(0, 0, 2, 0))]),
        chart_type: 51,
        axis_group: 1,
        fmt: Default::default(),
    });
    wb.doc_mut().drawing_mut(s).get_mut(c).unwrap().chart = Some(ch.clone());
    let cs = wb.add_chart_sheet_before("CS", None).unwrap();
    let k = wb.add_shape(cs, ShapeKind::Chart, "Chart", [0.0, 0.0, 480.0, 288.0]);
    wb.doc_mut().drawing_mut(cs).get_mut(k).unwrap().chart = Some(ch);
    wb.doc_mut().drawing_mut(cs).get_mut(k).unwrap().pos = xlcalc_model::drawing::Pos::Abs {
        x: 0,
        y: 0,
        w: 6_096_000,
        h: 3_657_600,
    };
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let back = crate::common::import_bytes(saved.bytes.clone()).unwrap();
    let w2 = &back.workbook;
    let s2 = w2.model().sheet_by_name("Data").unwrap().id;
    let d = w2.doc().drawing(s2).unwrap();
    assert_eq!(d.shapes.len(), 2);
    assert_eq!(d.shapes[0].text, "hi");
    assert_eq!(d.shapes[0].kind, ShapeKind::Auto(9));
    let c2 = d.shapes[1].chart.as_ref().unwrap();
    assert_eq!(c2.chart_type, 51);
    assert_eq!(c2.title, "T");
    assert_eq!(
        c2.series[0].values,
        Part::Refs(vec![(s2, Rect::new(0, 0, 2, 0))])
    );
    let cs2 = w2.model().sheet_by_name("CS").unwrap();
    assert_eq!(cs2.kind, xlcalc_model::workbook::SheetKind::Chart);
    let cd = w2.doc().drawing(cs2.id).unwrap();
    assert_eq!(cd.shapes.len(), 1);
    assert_eq!(cd.shapes[0].chart.as_ref().unwrap().series.len(), 1);

    let (bin, warns) = xlcalc_xlsx::xlsx_to_xlsb(&saved.bytes).unwrap();
    assert!(warns.is_empty(), "{warns:?}");
    let b2 = crate::common::import_bytes(bin).unwrap();
    let bs = b2.workbook.model().sheet_by_name("Data").unwrap().id;
    assert_eq!(b2.workbook.doc().drawing(bs).unwrap().shapes.len(), 2);
    let bc = b2.workbook.model().sheet_by_name("CS").unwrap();
    assert_eq!(bc.kind, xlcalc_model::workbook::SheetKind::Chart);

    let again = xlcalc_xlsx::save(
        w2.model(),
        &w2.book().save_data(),
        Some(&back.package),
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let p1 = xlcalc_xlsx::Package::read(&saved.bytes).unwrap();
    let p2 = xlcalc_xlsx::Package::read(&again.bytes).unwrap();
    for n in ["xl/drawings/drawing1.xml", "xl/charts/chart1.xml"] {
        assert_eq!(p1.part(n), p2.part(n), "{n}");
    }
}

#[test]
fn picture_bytes_round_trip() {
    use xlcalc_model::drawing::{Image, ShapeKind};
    let png = include_bytes!("../../../../conformance/files/pics/a.png").to_vec();
    let mut wb = xlcalc::Workbook::empty();
    let s = wb.add_sheet("P").unwrap();
    let id = wb.add_shape(s, ShapeKind::Picture, "Picture", [10.0, 20.0, 30.0, 15.0]);
    {
        let sh = wb.doc_mut().drawing_mut(s).get_mut(id).unwrap();
        sh.image = Some(Image {
            ext: "png".into(),
            bytes: png.clone(),
            linked: false,
            source: String::new(),
            embedded: true,
        });
        sh.lock_aspect = true;
        sh.alt_text = "logo".into();
    }
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let pkg = xlcalc_xlsx::Package::read(&saved.bytes).unwrap();
    assert_eq!(pkg.part("xl/media/image1.png"), Some(&png[..]));
    let back = crate::common::import_bytes(saved.bytes.clone()).unwrap();
    let s2 = back.workbook.model().sheet_by_name("P").unwrap().id;
    let d = back.workbook.doc().drawing(s2).unwrap();
    assert_eq!(d.shapes.len(), 1);
    let sh = &d.shapes[0];
    assert_eq!(sh.kind, ShapeKind::Picture);
    assert_eq!(sh.image.as_ref().map(|i| &i.bytes[..]), Some(&png[..]));
    assert!(sh.lock_aspect);
    assert_eq!(sh.alt_text, "logo");

    let (bin, _) = xlcalc_xlsx::xlsx_to_xlsb(&saved.bytes).unwrap();
    let b2 = crate::common::import_bytes(bin).unwrap();
    let bs = b2.workbook.model().sheet_by_name("P").unwrap().id;
    let bsh = &b2.workbook.doc().drawing(bs).unwrap().shapes[0];
    assert_eq!(bsh.image.as_ref().map(|i| &i.bytes[..]), Some(&png[..]));

    let again = xlcalc_xlsx::save(
        back.workbook.model(),
        &back.workbook.book().save_data(),
        Some(&back.package),
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let p2 = xlcalc_xlsx::Package::read(&again.bytes).unwrap();
    assert_eq!(
        pkg.part("xl/drawings/drawing1.xml"),
        p2.part("xl/drawings/drawing1.xml")
    );
    assert_eq!(p2.part("xl/media/image1.png"), Some(&png[..]));
}

#[test]
fn moved_shape_keeps_its_style_and_extlst() {
    use std::io::{Read, Write};
    use xlcalc_model::drawing::ShapeKind;
    let mut wb = xlcalc::Workbook::empty();
    let s = wb.add_sheet("S").unwrap();
    wb.add_shape(s, ShapeKind::Auto(1), "Rectangle", [10.0, 10.0, 50.0, 40.0]);
    let saved = xlcalc_xlsx::save(
        wb.model(),
        &wb.book().save_data(),
        None,
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();

    let mut zr = zip::ZipArchive::new(std::io::Cursor::new(saved.bytes.clone())).unwrap();
    let mut zw = zip::ZipWriter::new(std::io::Cursor::new(Vec::new()));
    for i in 0..zr.len() {
        let mut f = zr.by_index(i).unwrap();
        let name = f.name().unwrap().to_string();
        let mut data = Vec::new();
        f.read_to_end(&mut data).unwrap();
        if name == "xl/drawings/drawing1.xml" {
            let x = String::from_utf8(data).unwrap();
            let x = x.replace(
                "</xdr:spPr>",
                "<a:effectLst><a:outerShdw blurRad=\"50800\"/></a:effectLst><a:extLst><a:ext uri=\"{X}\"/></a:extLst></xdr:spPr><xdr:style><a:lnRef idx=\"2\"/></xdr:style>",
            );
            data = x.into_bytes();
        }
        zw.start_file(name, zip::write::SimpleFileOptions::default())
            .unwrap();
        zw.write_all(&data).unwrap();
    }
    let bytes = zw.finish().unwrap().into_inner();
    let mut back = crate::common::import_bytes(bytes).unwrap();
    let s2 = back.workbook.model().sheet_by_name("S").unwrap().id;
    let id = back.workbook.doc().drawing(s2).unwrap().shapes[0].id;
    back.workbook
        .set_shape_rect(s2, id, (1_270_000, 635_000, 635_000, 635_000));
    back.workbook
        .doc_mut()
        .drawing_mut(s2)
        .get_mut(id)
        .unwrap()
        .name = "Moved".into();
    let out = xlcalc_xlsx::save(
        back.workbook.model(),
        &back.workbook.book().save_data(),
        Some(&back.package),
        &xlcalc_xlsx::SaveOptions::default(),
    )
    .unwrap();
    let pkg = xlcalc_xlsx::Package::read(&out.bytes).unwrap();
    let x = String::from_utf8(pkg.part("xl/drawings/drawing1.xml").unwrap().to_vec()).unwrap();
    assert!(
        x.contains("outerShdw") && x.contains("{X}") && x.contains("lnRef"),
        "{x}"
    );
    assert!(x.contains("name=\"Moved\""), "{x}");
    assert!(x.contains("<a:off x=\"1270000\" y=\"635000\"/>"), "{x}");
}
