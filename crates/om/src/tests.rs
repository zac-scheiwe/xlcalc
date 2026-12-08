use xlcalc::Workbook;
use xlcalc_core::address::Rect;
use xlcalc_variant::{HResult, ObjectId, Variant};

use crate::app::{flags, Application, Call, DISPID_VALUE};
use crate::error::{DISP_E_BADPARAMCOUNT, DISP_E_PARAMNOTFOUND, DISP_E_UNKNOWNNAME};

fn app() -> Application<'static> {
    let mut wb = Workbook::empty();
    wb.add_sheet("Sheet1").unwrap();
    wb.add_sheet("Sheet2").unwrap();
    let mut app = Application::new();
    app.add_workbook(wb);
    app
}

fn obj(v: Variant) -> ObjectId {
    match v {
        Variant::Dispatch(Some(id)) => id,
        other => panic!("not an object: {other:?}"),
    }
}

fn get(app: &mut Application, h: ObjectId, member: &str, args: &[Variant]) -> Variant {
    app.invoke(h, member, Call::VB, args, &[]).unwrap()
}

fn range(app: &mut Application, a1: &str) -> ObjectId {
    let root = app.handle();
    obj(get(app, root, "Range", &[Variant::Bstr(a1.into())]))
}

fn put(app: &mut Application, h: ObjectId, member: &str, v: Variant) {
    app.invoke(h, member, Call::PUT, &[v], &[]).unwrap();
}

#[test]
fn arguments_bind_by_name_and_position() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!B2:D5");
    let named = a
        .invoke(
            r,
            "Offset",
            Call::VB,
            &[],
            &[("ColumnOffset", Variant::I4(1))],
        )
        .unwrap();
    let text = get(&mut a, obj(named), "Address", &[]);
    assert_eq!(text, Variant::Bstr("$C$2:$E$5".into()));

    let missing = Variant::Error(HResult::DISP_E_PARAMNOTFOUND.0);
    let moved = a
        .invoke(r, "Offset", Call::VB, &[missing, Variant::I4(2)], &[])
        .unwrap();
    assert_eq!(
        get(&mut a, obj(moved), "Address", &[]),
        Variant::Bstr("$D$2:$F$5".into())
    );
}

#[test]
fn a_named_argument_given_twice_is_refused() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!A1");
    let err = a
        .invoke(
            r,
            "Address",
            Call::VB,
            &[Variant::Bool(false)],
            &[("RowAbsolute", Variant::Bool(true))],
        )
        .unwrap_err();
    assert_eq!(err.hresult, DISP_E_PARAMNOTFOUND);
    assert_eq!(err.arg_err, Some(0));
}

#[test]
fn names_are_found_without_regard_to_case() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!A1");
    let ids = a.get_ids_of_names(r, "vAlUe2", &[]).unwrap();
    assert_eq!(ids.len(), 1);
    let err = a.get_ids_of_names(r, "Nope", &[]).unwrap_err();
    assert_eq!(err.hresult, DISP_E_UNKNOWNNAME);
    assert_eq!(err.ids, vec![-1]);
    let err = a.get_ids_of_names(r, "Address", &["Bogus"]).unwrap_err();
    assert_eq!(err.hresult.0 as u32, 0x800A_03EC);
    assert_eq!(err.ids, vec![0xec, -1]);
}

#[test]
fn a_property_with_no_parameters_hands_extra_arguments_to_the_default_member() {
    let mut a = app();
    let root = a.handle();
    let sheet = obj(get(
        &mut a,
        root,
        "Worksheets",
        &[Variant::Bstr("sheet2".into())],
    ));
    assert_eq!(
        get(&mut a, sheet, "Name", &[]),
        Variant::Bstr("Sheet2".into())
    );
    let cell = obj(get(
        &mut a,
        sheet,
        "Cells",
        &[Variant::I4(2), Variant::I4(3)],
    ));
    assert_eq!(
        get(&mut a, cell, "Address", &[]),
        Variant::Bstr("$C$2".into())
    );

    let r = range(&mut a, "Sheet1!A1");
    let err = a
        .invoke(
            r,
            "Offset",
            Call::VB,
            &[Variant::I4(1), Variant::I4(1), Variant::I4(1)],
            &[],
        )
        .unwrap_err();
    assert_eq!(err.hresult, DISP_E_BADPARAMCOUNT);
}

#[test]
fn the_default_member_reads_the_value() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!A1");
    put(&mut a, r, "Value2", Variant::R8(2.5));
    let v = a
        .invoke_dispid(r, DISPID_VALUE, Call::GET, &[], &[])
        .unwrap();
    assert_eq!(v, Variant::R8(2.5));
}

#[test]
fn dispatch_flags_select_the_member() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!A1");
    let method_only = Call {
        flags: flags::METHOD,
        lcid: 0x0409,
    };
    let err = a
        .invoke(
            r,
            "Offset",
            method_only,
            &[Variant::I4(1), Variant::I4(1)],
            &[],
        )
        .unwrap_err();
    assert_eq!(err.hresult.0 as u32, 0x8002_0003);

    let err = a
        .invoke(r, "Row", Call::PUT, &[Variant::I4(5)], &[])
        .unwrap_err();
    assert_eq!(err.hresult, DISP_E_BADPARAMCOUNT);
}

#[test]
fn values_come_back_as_the_variants_excel_gives() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!A1:A3");
    let a1 = range(&mut a, "Sheet1!A1");
    put(&mut a, a1, "Value2", Variant::R8(44000.0));
    put(
        &mut a,
        a1,
        "NumberFormat",
        Variant::Bstr("yyyy-mm-dd".into()),
    );
    assert_eq!(get(&mut a, a1, "Value", &[]), Variant::Date(44000.0));
    assert_eq!(get(&mut a, a1, "Value2", &[]), Variant::R8(44000.0));
    assert_eq!(
        get(&mut a, a1, "Text", &[]),
        Variant::Bstr("2020-06-18".into())
    );
    let a2 = range(&mut a, "Sheet1!A2");
    put(&mut a, a2, "Formula", Variant::Bstr("=NA()".into()));
    assert_eq!(
        get(&mut a, a2, "Value2", &[]),
        Variant::Error(0x800A_07FA_u32 as i32)
    );
    let Variant::Array(arr) = get(&mut a, r, "Value2", &[]) else {
        panic!("a block reads as an array");
    };
    assert_eq!(arr.bounds, vec![(1, 3), (1, 1)]);
    assert_eq!(arr.data[2], Variant::Empty);
}

#[test]
fn text_is_read_with_the_locale_of_the_call() {
    let mut a = app();
    let us = range(&mut a, "Sheet1!A1");
    let nz = range(&mut a, "Sheet1!A2");
    let text = Variant::Bstr("1/2/2020".into());
    a.invoke(us, "Value2", Call::PUT, std::slice::from_ref(&text), &[])
        .unwrap();
    let call = Call {
        flags: flags::PUT,
        lcid: 5129,
    };
    a.invoke(nz, "Value2", call, &[text], &[]).unwrap();
    assert_eq!(get(&mut a, us, "Value2", &[]), Variant::R8(43832.0));
    assert_eq!(get(&mut a, nz, "Value2", &[]), Variant::R8(43862.0));

    let german = Call {
        flags: flags::GET,
        lcid: 1031,
    };
    let err = a.invoke(us, "Value2", german, &[], &[]).unwrap_err();
    assert_eq!(err.scode, 0x8002_8018_u32 as i32);
}

#[test]
fn a_released_handle_is_refused() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!A1");
    a.release(r);
    let err = a.invoke(r, "Address", Call::VB, &[], &[]).unwrap_err();
    assert_eq!(err.hresult.0 as u32, 0x8002_0003);
    assert!(a.type_name(r).is_none());

    let again = range(&mut a, "Sheet1!A2");
    assert_ne!(again, r);
    assert!(a.invoke(r, "Address", Call::VB, &[], &[]).is_err());
}

#[test]
fn collections_enumerate() {
    let mut a = app();
    let root = a.handle();
    let sheets = obj(get(&mut a, root, "Worksheets", &[]));
    let Variant::Unknown(Some(e)) = get(&mut a, sheets, "_NewEnum", &[]) else {
        panic!("_NewEnum gives an enumerator");
    };
    let first = a.enum_next(e, 1);
    assert_eq!(first.len(), 1);
    let rest = a.enum_next(e, 5);
    assert_eq!(rest.len(), 1);
    assert!(a.enum_next(e, 1).is_empty());
    a.enum_reset(e);
    assert_eq!(a.enum_next(e, 5).len(), 2);
    let name = get(&mut a, obj(first[0].clone()), "Name", &[]);
    assert_eq!(name, Variant::Bstr("Sheet1".into()));
}

#[test]
fn names_add_read_and_delete() {
    let mut a = app();
    let root = a.handle();
    let names = obj(get(&mut a, root, "Names", &[]));
    let n = a
        .invoke(
            names,
            "Add",
            Call::VB,
            &[],
            &[
                ("Name", Variant::Bstr("total".into())),
                ("RefersTo", Variant::Bstr("=Sheet1!$B$2:$C$3".into())),
            ],
        )
        .unwrap();
    let n = obj(n);
    assert_eq!(get(&mut a, n, "Name", &[]), Variant::Bstr("total".into()));
    assert_eq!(
        get(&mut a, n, "RefersTo", &[]),
        Variant::Bstr("=Sheet1!$B$2:$C$3".into())
    );
    assert_eq!(
        get(&mut a, n, "RefersToR1C1", &[]),
        Variant::Bstr("=Sheet1!R2C2:R3C3".into())
    );
    let r = obj(get(&mut a, n, "RefersToRange", &[]));
    assert_eq!(get(&mut a, r, "Count", &[]), Variant::I4(4));
    assert_eq!(get(&mut a, names, "Count", &[]), Variant::I4(1));
    get(&mut a, n, "Delete", &[]);
    assert_eq!(get(&mut a, names, "Count", &[]), Variant::I4(0));
    let err = a
        .invoke(
            names,
            "Item",
            Call::VB,
            &[Variant::Bstr("total".into())],
            &[],
        )
        .unwrap_err();
    assert_eq!(err.number, 1004);
}

#[test]
fn r1c1_formulas_convert_to_a1() {
    let grid = crate::addr::Grid::default();
    use crate::range::r1c1_to_a1;
    assert_eq!(r1c1_to_a1(grid, "=RC[-1]+1", 0, 13).unwrap(), "=M1+1");
    assert_eq!(
        r1c1_to_a1(grid, "=SUM(R[-1]C[-1],R2C2)", 5, 5).unwrap(),
        "=SUM(E5,$B$2)"
    );
    assert_eq!(
        r1c1_to_a1(grid, "=ROUND(R1C1,0)&\"RC\"", 3, 3).unwrap(),
        "=ROUND($A$1,0)&\"RC\""
    );
}

#[test]
fn added_workbook_takes_puts() {
    let mut a = Application::new();
    let root = a.handle();
    let books = obj(get(&mut a, root, "Workbooks", &[]));
    let wb = obj(a.invoke(books, "Add", Call::VB, &[], &[]).unwrap());
    let sheets = obj(get(&mut a, wb, "Worksheets", &[]));
    let ws = obj(get(&mut a, sheets, "Item", &[Variant::I4(1)]));
    let r = obj(get(&mut a, ws, "Range", &[Variant::Bstr("A1".into())]));
    a.invoke(
        r,
        "Value2",
        Call { flags: 4, lcid: 0 },
        &[Variant::I4(2)],
        &[],
    )
    .unwrap();
}

#[test]
fn save_as_and_open_go_through_the_file_system() {
    let mut a = app();
    let fs = crate::files::MemFs::new();
    fs.add_folder(r"C:\out");
    a.set_file_system(Box::new(fs));
    let root = a.handle();
    let r = range(&mut a, "Sheet1!A1");
    put(&mut a, r, "Value2", Variant::R8(4.0));
    let book = obj(get(&mut a, root, "ActiveWorkbook", &[]));

    let bad = a.invoke(
        book,
        "SaveAs",
        Call::VB,
        &[Variant::Bstr(r"C:\out\x.xlsm".into()), Variant::I4(51)],
        &[],
    );
    assert!(bad.is_err());
    assert!(a
        .invoke(
            book,
            "SaveAs",
            Call::VB,
            &[Variant::Bstr(r"C:\nope\x.xlsx".into())],
            &[],
        )
        .is_err());
    get(&mut a, book, "SaveAs", &[Variant::Bstr(r"C:\out\x".into())]);
    assert_eq!(
        get(&mut a, book, "Name", &[]),
        Variant::Bstr("x.xlsx".into())
    );
    assert_eq!(
        get(&mut a, book, "Path", &[]),
        Variant::Bstr(r"C:\out".into())
    );
    assert_eq!(get(&mut a, book, "FileFormat", &[]), Variant::R8(51.0));
    assert_eq!(get(&mut a, book, "Saved", &[]), Variant::Bool(true));
    get(
        &mut a,
        book,
        "SaveCopyAs",
        &[Variant::Bstr(r"C:\out\copy.xlsx".into())],
    );
    get(&mut a, book, "Close", &[]);
    let books = obj(get(&mut a, root, "Workbooks", &[]));
    assert_eq!(get(&mut a, books, "Count", &[]), Variant::I4(0));
    let copy = obj(get(
        &mut a,
        books,
        "Open",
        &[Variant::Bstr(r"C:\out\copy.xlsx".into())],
    ));
    assert_eq!(
        get(&mut a, copy, "Name", &[]),
        Variant::Bstr("copy.xlsx".into())
    );
    let r = range(&mut a, "Sheet1!A1");
    assert_eq!(get(&mut a, r, "Value2", &[]), Variant::R8(4.0));

    get(
        &mut a,
        copy,
        "SaveAs",
        &[Variant::Bstr(r"C:\out\t.csv".into()), Variant::I4(6)],
    );
    assert_eq!(get(&mut a, copy, "FileFormat", &[]), Variant::R8(6.0));
    let sheet = obj(get(&mut a, copy, "ActiveSheet", &[]));
    assert_eq!(get(&mut a, sheet, "Name", &[]), Variant::Bstr("t".into()));
}

#[test]
fn new_workbooks_skip_reserved_numbers() {
    let mut a = Application::new();
    a.reserve_book_numbers(&[1, 4]);
    let root = a.handle();
    let books = obj(get(&mut a, root, "Workbooks", &[]));
    let mut names = Vec::new();
    for _ in 0..3 {
        let b = obj(get(&mut a, books, "Add", &[]));
        names.push(get(&mut a, b, "Name", &[]));
    }
    assert_eq!(
        names,
        ["Book2", "Book3", "Book5"].map(|n| Variant::Bstr(n.into()))
    );
}

#[test]
fn form_controls_follow_their_linked_cell() {
    let mut a = app();
    let root = a.handle();
    let ws = obj(get(&mut a, root, "Worksheets", &[Variant::I4(1)]));
    let boxes = obj(get(&mut a, ws, "CheckBoxes", &[]));
    let add = [10.0, 10.0, 60.0, 20.0].map(Variant::R8);
    let cb = obj(get(&mut a, boxes, "Add", &add));
    assert_eq!(
        get(&mut a, cb, "Name", &[]),
        Variant::Bstr("Check Box 1".into())
    );
    put(&mut a, cb, "LinkedCell", Variant::Bstr("e1".into()));
    assert_eq!(
        get(&mut a, cb, "LinkedCell", &[]),
        Variant::Bstr("E1".into())
    );

    assert_eq!(get(&mut a, cb, "Value", &[]), Variant::I4(-4146));
    put(&mut a, cb, "Value", Variant::I4(1));
    assert_eq!(get(&mut a, cb, "Value", &[]), Variant::R8(1.0));
    let e1 = range(&mut a, "Sheet1!E1");
    assert_eq!(get(&mut a, e1, "Value", &[]), Variant::Bool(true));

    put(&mut a, e1, "Value", Variant::I4(0));
    assert_eq!(get(&mut a, cb, "Value", &[]), Variant::I4(-4146));
    put(&mut a, e1, "Value", Variant::Bstr("txt".into()));
    assert_eq!(get(&mut a, cb, "Value", &[]), Variant::I4(-4146));

    let book = a.active_workbook().unwrap();
    let sheet = a.engine(book).unwrap().model.sheet_at(0).id;
    assert_eq!(a.click_control(book, sheet, "Check Box 1").unwrap(), None);
    assert_eq!(get(&mut a, cb, "Value", &[]), Variant::R8(1.0));
    assert_eq!(get(&mut a, e1, "Value", &[]), Variant::Bool(true));
    let code = "Public Function Fn()\r\n  Worksheets(1).Range(\"F1\").Value = Application.Caller\r\n  Fn = 7\r\nEnd Function\r\n";
    let module = xlcalc_vba::SourceModule {
        name: "Module1".into(),
        kind: xlcalc_vba::ModuleKind::Standard,
        source: code.into(),
    };
    assert!(a.add_vba_module(book, module).unwrap().is_empty());
    put(&mut a, cb, "OnAction", Variant::Bstr("Fn".into()));
    let r = a.click_control(book, sheet, "Check Box 1").unwrap();
    assert_eq!(r, Some(Variant::I2(7)));
    assert_eq!(get(&mut a, e1, "Value", &[]), Variant::Bool(false));
    let f1 = range(&mut a, "Sheet1!F1");
    assert_eq!(
        get(&mut a, f1, "Value", &[]),
        Variant::Bstr("Check Box 1".into())
    );

    put(&mut a, cb, "OnAction", Variant::Bstr("NoSuch".into()));
    assert!(a.click_control(book, sheet, "Check Box 1").is_err());
}

#[test]
fn the_default_host_refuses_dialogs_and_queues_on_time() {
    let mut a = app();
    let book = a.active_workbook().unwrap();
    let code = "Public Function Ask()\r\n  Ask = MsgBox(\"Go?\", vbYesNo, \"T\")\r\nEnd Function\r\nPublic Sub Later()\r\n  Worksheets(1).Range(\"A1\").Value = 5\r\nEnd Sub\r\nPublic Sub Plan()\r\n  Application.OnTime 1, \"Later\"\r\n  DoEvents\r\n  Debug.Print \"x\"; 1\r\nEnd Sub\r\n";
    let module = xlcalc_vba::SourceModule {
        name: "Module1".into(),
        kind: xlcalc_vba::ModuleKind::Standard,
        source: code.into(),
    };
    assert!(a.add_vba_module(book, module).unwrap().is_empty());
    let e = a.run("Ask", &[]).unwrap_err();
    assert!(
        e.to_string().contains("not supported by xlcalc: MsgBox"),
        "{e}"
    );
    a.run("Plan", &[]).unwrap();
    assert_eq!(a.on_time_queue().len(), 1);
    assert_eq!(a.on_time_queue()[0].procedure, "Later");

    assert!(a.run_on_time(0.5).is_empty());
    let done = a.run_on_time(2.0);
    assert_eq!(done.len(), 1, "{done:?}");
    assert!(done[0].is_ok(), "{done:?}");
    assert!(a.on_time_queue().is_empty());
    let a1 = range(&mut a, "Sheet1!A1");
    assert_eq!(get(&mut a, a1, "Value", &[]), Variant::R8(5.0));

    struct Yes(std::sync::Arc<std::sync::Mutex<Vec<String>>>);
    impl crate::Host for Yes {
        fn msg_box(
            &mut self,
            prompt: &str,
            buttons: i32,
            title: &str,
        ) -> Result<i32, crate::OmError> {
            self.0
                .lock()
                .unwrap()
                .push(format!("{prompt}|{buttons}|{title}"));
            Ok(6)
        }
        fn debug_print(&mut self, line: &str) {
            self.0.lock().unwrap().push(line.to_string());
        }
    }
    let log = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
    a.set_host(Box::new(Yes(log.clone())));
    assert_eq!(a.run("Ask", &[]).unwrap(), Variant::I2(6));
    a.run("Plan", &[]).unwrap();
    assert_eq!(*log.lock().unwrap(), ["Go?|4|T", "x 1 "]);
}

#[test]
fn links_follow_open_source() {
    let mut a = Application::new();
    let root = a.handle();
    let wbs = obj(get(&mut a, root, "Workbooks", &[]));
    let src = obj(get(&mut a, wbs, "Add", &[]));
    let sname = match get(&mut a, src, "Name", &[]) {
        Variant::Bstr(s) => s,
        v => panic!("{v:?}"),
    };
    let r = range(&mut a, "A1");
    put(&mut a, r, "Value2", Variant::R8(5.0));
    let dst = obj(get(&mut a, wbs, "Add", &[]));
    let _ = dst;
    let d = range(&mut a, "A1");
    put(
        &mut a,
        d,
        "Formula",
        Variant::Bstr(format!("=[{sname}]Sheet1!A1+1")),
    );
    assert_eq!(get(&mut a, d, "Value2", &[]), Variant::R8(6.0));
    put(&mut a, r, "Value2", Variant::R8(8.0));
    assert_eq!(get(&mut a, d, "Value2", &[]), Variant::R8(9.0));
}

#[test]
fn closed_source_prints_with_path() {
    let mut a = Application::new();
    let root = a.handle();
    let wbs = obj(get(&mut a, root, "Workbooks", &[]));
    let src = obj(a.invoke(wbs, "Add", Call::VB, &[], &[]).unwrap());
    let r = range(&mut a, "A1");
    put(&mut a, r, "Value2", Variant::R8(5.0));
    let dir = std::env::temp_dir().join("xlcalc_links_t1");
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("srcx.xlsx").to_string_lossy().to_string();
    a.invoke(src, "SaveAs", Call::VB, &[Variant::Bstr(path.clone())], &[])
        .unwrap();
    let dst = obj(a.invoke(wbs, "Add", Call::VB, &[], &[]).unwrap());
    let _ = dst;
    let d = range(&mut a, "A1");
    put(
        &mut a,
        d,
        "Formula",
        Variant::Bstr("=[srcx.xlsx]Sheet1!A1+1".into()),
    );
    a.invoke(src, "Close", Call::VB, &[Variant::Bool(false)], &[])
        .unwrap();
    let f = get(&mut a, d, "Formula", &[]);
    assert_eq!(
        f,
        Variant::Bstr(format!(
            "='{}{}[srcx.xlsx]Sheet1'!A1+1",
            dir.to_string_lossy(),
            std::path::MAIN_SEPARATOR
        ))
    );
    assert_eq!(get(&mut a, d, "Value2", &[]), Variant::R8(6.0));
}

#[test]
fn external_names_follow_open_source() {
    let mut a = Application::new();
    let root = a.handle();
    let wbs = obj(get(&mut a, root, "Workbooks", &[]));
    let src = obj(a.invoke(wbs, "Add", Call::VB, &[], &[]).unwrap());
    let sname = match get(&mut a, src, "Name", &[]) {
        Variant::Bstr(s) => s,
        v => panic!("{v:?}"),
    };
    let r = range(&mut a, "A2");
    put(&mut a, r, "Value2", Variant::R8(7.0));
    let names = obj(get(&mut a, src, "Names", &[]));
    a.invoke(
        names,
        "Add",
        Call::VB,
        &[
            Variant::Bstr("One".into()),
            Variant::Bstr("=Sheet1!$A$2".into()),
        ],
        &[],
    )
    .unwrap();
    let _dst = obj(a.invoke(wbs, "Add", Call::VB, &[], &[]).unwrap());
    let d = range(&mut a, "A1");
    put(&mut a, d, "Formula", Variant::Bstr(format!("={sname}!One")));
    assert_eq!(
        get(&mut a, d, "Formula", &[]),
        Variant::Bstr(format!("={sname}!One"))
    );
    assert_eq!(get(&mut a, d, "Value2", &[]), Variant::R8(7.0));
    a.invoke(src, "Activate", Call::VB, &[], &[]).unwrap();
    let r2 = range(&mut a, "A2");
    put(&mut a, r2, "Value2", Variant::R8(9.0));
    assert_eq!(get(&mut a, d, "Value2", &[]), Variant::R8(9.0));
}

#[test]
fn range_of_range_counts_from_the_first_cell() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!C3:E5");
    let two = |a: &mut Application, x: &str, y: &str| {
        let v = a
            .invoke(
                r,
                "Range",
                Call::VB,
                &[Variant::Bstr(x.into()), Variant::Bstr(y.into())],
                &[],
            )
            .unwrap();
        get(a, obj(v), "Address", &[])
    };
    assert_eq!(two(&mut a, "A1", "B2"), Variant::Bstr("$C$3:$D$4".into()));
    assert_eq!(two(&mut a, "B2", "A1"), Variant::Bstr("$C$3:$D$4".into()));
    let union = a
        .invoke(r, "Range", Call::VB, &[Variant::Bstr("A1,B2".into())], &[])
        .unwrap();
    assert_eq!(
        get(&mut a, obj(union), "Address", &[]),
        Variant::Bstr("$C$3,$D$4".into())
    );
    for bad in ["Sheet2!A1", "", "A1,C3"] {
        assert!(a
            .invoke(
                r,
                "Range",
                Call::VB,
                &[Variant::Bstr("A1".into()), Variant::Bstr(bad.into())],
                &[]
            )
            .is_err());
    }
}

#[test]
fn value_put_of_formula_text_is_legacy_and_fills_relative() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!K1:K2");
    put(&mut a, r, "Value2", Variant::Bstr("=ROW(1:2)".into()));
    let k2 = range(&mut a, "Sheet1!K2");
    assert_eq!(
        get(&mut a, k2, "Formula", &[]),
        Variant::Bstr("=ROW(2:3)".into())
    );

    let k4 = range(&mut a, "Sheet1!K4");
    put(&mut a, k4, "Value2", Variant::Bstr("=A1:A2".into()));
    assert!(matches!(get(&mut a, k4, "Value2", &[]), Variant::Error(_)));
}

#[test]
fn r1c1_address_of_whole_row_and_column_is_one_part() {
    let mut a = app();
    let col = range(&mut a, "Sheet1!A:A");
    let f = Variant::Bool(false);
    assert_eq!(
        get(
            &mut a,
            col,
            "Address",
            &[f.clone(), f.clone(), Variant::I4(2)]
        ),
        Variant::Bstr("C".into())
    );
    let row = range(&mut a, "Sheet1!1:1");
    assert_eq!(
        get(&mut a, row, "Address", &[f.clone(), f, Variant::I4(2)]),
        Variant::Bstr("R".into())
    );
}

#[test]
fn range_item_text_and_value_index_follow_the_hr_chains() {
    let mut a = app();
    let r = range(&mut a, "B2:D5");

    let c = obj(get(
        &mut a,
        r,
        "Item",
        &[Variant::I4(2), Variant::Bstr("B".into())],
    ));
    assert_eq!(get(&mut a, c, "Address", &[]), Variant::Bstr("$C$3".into()));

    assert!(a
        .invoke(
            r,
            "Item",
            Call::VB,
            &[Variant::I4(1), Variant::Bstr("B:C".into())],
            &[]
        )
        .is_err());

    assert!(a
        .invoke(r, "Value", Call::VB, &[Variant::I4(13)], &[])
        .is_err());
    let h = range(&mut a, "H1");
    let e = a
        .invoke(
            h,
            "Value",
            Call::PUT,
            &[Variant::I4(12), Variant::R8(1.0)],
            &[],
        )
        .unwrap_err();
    assert_eq!(e.scode, crate::error::E_NOTIMPL.0);
}

#[test]
fn sz_to_ref_reads_one_block_and_allows_leading_spaces_only() {
    use crate::addr::sz_to_ref;
    assert_eq!(sz_to_ref("B", true), Some(Rect::new(0, 1, 1_048_575, 1)));
    assert_eq!(sz_to_ref(" 2:3", true), Some(Rect::new(1, 0, 2, 16_383)));
    assert_eq!(sz_to_ref("2: 3", true), None);
    assert_eq!(sz_to_ref("A1", false), Some(Rect::cell(0, 0)));
    assert_eq!(sz_to_ref("A1", true), Some(Rect::cell(0, 0)));
}

#[test]
fn sheet_visible_put_floors_and_reads_the_number_as_very_hidden() {
    let mut a = app();
    let root = a.handle();
    let name = Variant::Bstr("Sheet2".into());
    let sheet = obj(get(&mut a, root, "Worksheets", &[name]));
    for (value, state) in [(-0.5, -1), (0.4, 2), (0.0, 0), (1.9, -1), (2.5, 2)] {
        put(&mut a, sheet, "Visible", Variant::R8(value));
        let now = get(&mut a, sheet, "Visible", &[]);
        assert_eq!(now, Variant::I4(state), "{value}");
    }
    for value in [-1.5, 3.0] {
        let refused = a.invoke(sheet, "Visible", Call::PUT, &[Variant::R8(value)], &[]);
        assert!(refused.is_err(), "{value}");
    }
}

#[test]
fn sheets_add_floors_the_type_and_translates_whole_constants() {
    let mut a = app();
    let root = a.handle();
    let sheets = obj(get(&mut a, root, "Sheets", &[]));
    let mut add = |ty: Variant| {
        a.invoke(sheets, "Add", Call::VB, &[], &[("Type", ty)])
            .is_ok()
    };
    assert!(add(Variant::R8(1.9)));
    assert!(add(Variant::I4(-4167)));
    assert!(add(Variant::Bstr("Worksheet".into())));
    assert!(!add(Variant::R8(-4167.9)));
    assert!(!add(Variant::I4(5)));
    assert!(!add(Variant::R8(0.9)));
}

#[test]
fn a_move_out_of_the_workbook_counts_the_visible_sheets() {
    let mut a = app();
    let root = a.handle();
    let sheets = obj(get(&mut a, root, "Sheets", &[]));
    let second = obj(get(&mut a, root, "Sheets", &[Variant::I4(2)]));
    put(&mut a, second, "Visible", Variant::I4(0));

    for i in [1, 2] {
        let sheet = obj(get(&mut a, root, "Sheets", &[Variant::I4(i)]));
        let refused = a.invoke(sheet, "Move", Call::VB, &[], &[]);
        assert!(refused.is_err(), "{i}");
    }

    assert!(a.invoke(sheets, "Move", Call::VB, &[], &[]).is_ok());

    let moved = obj(get(&mut a, root, "Sheets", &[Variant::I4(2)]));
    assert_eq!(get(&mut a, moved, "Visible", &[]), Variant::I4(0));
}

#[test]
fn add_takes_a_title_in_either_case_and_each_collection_its_own_kind() {
    let mut a = app();
    let root = a.handle();
    let sheets = obj(get(&mut a, root, "Sheets", &[]));
    let mut add = |ty: &str| {
        let ty = Variant::Bstr(ty.into());
        a.invoke(sheets, "Add", Call::VB, &[], &[("Type", ty)])
            .is_ok()
    };
    assert!(add("cHaRt"));
    assert!(add("ms excel 5.0 dialog"));
    assert!(!add("Dialog"));
    for collection in ["Modules", "DialogSheets"] {
        let c = obj(get(&mut a, root, collection, &[]));
        let before = get(&mut a, c, "Count", &[]);
        obj(get(&mut a, c, "Add", &[]));
        assert_ne!(get(&mut a, c, "Count", &[]), before, "{collection}");
    }
}

#[test]
fn open_arguments_are_checked_before_the_file_is_sought() {
    let mut a = app();
    let root = a.handle();
    let books = obj(get(&mut a, root, "Workbooks", &[]));
    let mut sought = |method: &str, named: (&str, Variant)| {
        let file = Variant::Bstr(r"C:\none.txt".into());
        let e = a
            .invoke(books, method, Call::VB, &[file], &[named])
            .unwrap_err();
        format!("{e:?}").contains("find")
    };
    let text = |n: usize| Variant::Bstr("x".repeat(n));
    assert!(sought("Open", ("UpdateLinks", Variant::R8(3.9))));
    assert!(!sought("Open", ("UpdateLinks", Variant::I4(4))));
    assert!(sought("Open", ("Password", text(255))));
    assert!(!sought("Open", ("Password", text(256))));
    assert!(sought("Open", ("WriteResPassword", text(15))));
    assert!(!sought("Open", ("WriteResPassword", text(16))));
    assert!(!sought("Open", ("Format", Variant::I4(6))));
    assert!(sought("OpenText", ("Origin", Variant::I4(65001))));
    assert!(!sought("OpenText", ("Origin", Variant::I4(5))));
    assert!(!sought("OpenText", ("StartRow", Variant::I4(0))));
    assert!(sought("OpenText", ("DecimalSeparator", text(1))));
    assert!(!sought("OpenText", ("DecimalSeparator", text(2))));
}

#[test]
fn an_object_put_to_a_format_property_gives_its_default_property() {
    let mut a = app();
    let source = range(&mut a, "Sheet1!H1");
    let cell = range(&mut a, "Sheet1!B2");
    let font = obj(get(&mut a, cell, "Font", &[]));
    let object = Variant::Dispatch(Some(source));
    put(&mut a, source, "Value2", Variant::R8(12.0));
    put(&mut a, font, "Color", object.clone());
    assert_eq!(get(&mut a, font, "Color", &[]), Variant::R8(12.0));

    put(&mut a, source, "Value2", Variant::Bool(true));
    assert!(a
        .invoke(font, "Color", Call::PUT, &[Variant::Bool(true)], &[])
        .is_err());
    put(&mut a, font, "Color", object.clone());
    assert_eq!(get(&mut a, font, "Color", &[]), Variant::R8(0.0));
    put(&mut a, font, "Bold", object);
    assert_eq!(get(&mut a, font, "Bold", &[]), Variant::Bool(true));

    let several = range(&mut a, "Sheet1!H1:H3");
    let root = a.handle();
    let sheet = obj(get(&mut a, root, "Worksheets", &[Variant::I4(1)]));
    for (member, id) in [
        ("Color", several),
        ("Color", sheet),
        ("TintAndShade", several),
    ] {
        let value = [Variant::Dispatch(Some(id))];
        assert!(a.invoke(font, member, Call::PUT, &value, &[]).is_err());
    }
}

#[test]
fn characters_count_without_a_length_needs_the_editor() {
    let mut a = app();
    let number = range(&mut a, "Sheet1!A1");
    put(&mut a, number, "Value2", Variant::R8(12.0));
    let blank = range(&mut a, "Sheet1!A2");
    let mut count = |cell, span: &[i32]| {
        let span: Vec<Variant> = span.iter().map(|n| Variant::I4(*n)).collect();
        let part = obj(get(&mut a, cell, "Characters", &span));
        a.invoke(part, "Count", Call::VB, &[], &[]).ok()
    };
    assert_eq!(count(number, &[]), None);
    assert_eq!(count(number, &[2]), None);
    assert_eq!(count(number, &[2, 0]), None);
    assert_eq!(count(number, &[2, 1]), Some(Variant::I4(2)));
    assert_eq!(count(blank, &[]), Some(Variant::I4(0)));
    assert_eq!(count(blank, &[2, 0]), Some(Variant::I4(0)));
}

#[test]
fn rich_runs_count_in_the_common_font() {
    let mut a = app();
    let pair = range(&mut a, "Sheet1!A1:B1");
    let first = range(&mut a, "Sheet1!A1");
    put(&mut a, first, "Value2", Variant::Bstr("abcdef".into()));
    let span = [Variant::I4(1), Variant::I4(3)];
    let part = obj(get(&mut a, first, "Characters", &span));
    let part_font = obj(get(&mut a, part, "Font", &[]));
    put(&mut a, part_font, "Bold", Variant::Bool(true));
    let both = obj(get(&mut a, pair, "Font", &[]));
    assert_eq!(get(&mut a, both, "Bold", &[]), Variant::Null);
    assert_eq!(get(&mut a, both, "Italic", &[]), Variant::Bool(false));
    put(&mut a, both, "Bold", Variant::Bool(false));
    assert_eq!(get(&mut a, both, "Bold", &[]), Variant::Bool(false));
}

#[test]
fn notes_and_controls_share_a_name_counter_and_notes_end_the_shapes() {
    let mut a = app();
    let r = range(&mut a, "Sheet1!B2");
    get(&mut a, r, "AddComment", &[Variant::Bstr("n".into())]);
    let root = a.handle();
    let ws = obj(get(&mut a, root, "Worksheets", &[Variant::I4(1)]));
    let boxes = obj(get(&mut a, ws, "CheckBoxes", &[]));
    let add = [10.0, 10.0, 60.0, 20.0].map(Variant::R8);
    let cb = obj(get(&mut a, boxes, "Add", &add));
    assert_eq!(
        get(&mut a, cb, "Name", &[]),
        Variant::Bstr("Check Box 2".into())
    );
    let shapes = obj(get(&mut a, ws, "Shapes", &[]));
    assert_eq!(get(&mut a, shapes, "Count", &[]), Variant::I4(2));
    let last = obj(get(&mut a, shapes, "Item", &[Variant::I4(2)]));
    assert_eq!(
        get(&mut a, last, "Name", &[]),
        Variant::Bstr("Comment 1".into())
    );
}

#[test]
fn add_takes_another_books_sheet_by_position() {
    let mut a = Application::new();
    let root = a.handle();
    let books = obj(get(&mut a, root, "Workbooks", &[]));
    let source = obj(get(&mut a, books, "Add", &[]));
    let source_sheets = obj(get(&mut a, source, "Worksheets", &[]));
    get(&mut a, source_sheets, "Add", &[]);
    get(&mut a, source_sheets, "Add", &[]);
    get(&mut a, source_sheets, "Add", &[]);
    let target = obj(get(&mut a, books, "Add", &[]));
    let sheets = obj(get(&mut a, target, "Sheets", &[]));
    let Variant::I4(n) = get(&mut a, sheets, "Count", &[]) else {
        panic!("no count");
    };
    let peer = |a: &mut Application, p: i32| get(a, source_sheets, "Item", &[Variant::I4(p)]);
    let missing = Variant::Error(HResult::DISP_E_PARAMNOTFOUND.0);
    let before = peer(&mut a, n);
    let made = obj(get(&mut a, sheets, "Add", &[before]));
    assert_eq!(get(&mut a, made, "Index", &[]), Variant::I4(n));

    let past = peer(&mut a, n + 2);
    assert!(a.invoke(sheets, "Add", Call::VB, &[past], &[]).is_err());
    let past = peer(&mut a, n + 2);
    assert!(a
        .invoke(sheets, "Add", Call::VB, &[missing.clone(), past], &[])
        .is_err());
    let last = peer(&mut a, n + 1);
    let made = obj(get(&mut a, sheets, "Add", &[missing, last]));
    assert_eq!(get(&mut a, made, "Index", &[]), Variant::I4(n + 2));
}

#[test]
fn table_style_local_names() {
    use crate::tables::style_local_name;
    assert_eq!(
        style_local_name("tablestylemedium2"),
        "Table Style Medium 2"
    );
    assert_eq!(
        style_local_name("SlicerStyleOther1"),
        "Slicer Style Other 1"
    );
    assert_eq!(
        style_local_name("TimeSlicerStyleDark6"),
        "Timeline Style Dark 6"
    );
    assert_eq!(style_local_name("MyStyle1"), "MyStyle1");
}

#[test]
#[ignore]
fn timing_range_formula_over_many_cells() {
    for (label, text) in [
        ("=SUM(A1:B1)*2", "Formula"),
        ("=SUM(A1:B1)*2", "Formula2"),
        ("5", "Formula"),
    ] {
        let mut a = app();
        let r = range(&mut a, "Sheet1!C1:C50000");
        let t = std::time::Instant::now();
        put(&mut a, r, text, Variant::Bstr(label.into()));
        eprintln!("Range.{text} {label} over 50000 cells: {:?}", t.elapsed());
    }
}

#[test]
fn thread_mode_and_count_are_stored_and_turn_mtc_on() {
    let mut a = app();
    let root = a.handle();
    let mtc = obj(get(&mut a, root, "MultiThreadedCalculation", &[]));
    let auto = crate::objects::processor_count();
    assert_eq!(get(&mut a, mtc, "ThreadMode", &[]), Variant::I4(0));
    assert_eq!(get(&mut a, mtc, "ThreadCount", &[]), Variant::I4(auto));

    put(&mut a, mtc, "Enabled", Variant::Bool(false));
    assert_eq!(get(&mut a, mtc, "ThreadCount", &[]), Variant::I4(1));
    put(&mut a, mtc, "ThreadMode", Variant::I4(1));
    assert_eq!(get(&mut a, mtc, "Enabled", &[]), Variant::Bool(true));
    assert_eq!(get(&mut a, mtc, "ThreadMode", &[]), Variant::I4(1));
    assert_eq!(get(&mut a, mtc, "ThreadCount", &[]), Variant::I4(auto));

    put(&mut a, mtc, "ThreadMode", Variant::I4(0));
    put(&mut a, mtc, "ThreadCount", Variant::I4(3));
    assert_eq!(get(&mut a, mtc, "ThreadMode", &[]), Variant::I4(1));
    assert_eq!(get(&mut a, mtc, "ThreadCount", &[]), Variant::I4(3));
    put(&mut a, mtc, "ThreadMode", Variant::I4(0));
    assert_eq!(get(&mut a, mtc, "ThreadCount", &[]), Variant::I4(auto));

    for (m, v) in [("ThreadMode", 2), ("ThreadCount", 0), ("ThreadCount", 1025)] {
        assert!(a.invoke(mtc, m, Call::PUT, &[Variant::I4(v)], &[]).is_err());
    }
    assert_eq!(get(&mut a, mtc, "ThreadMode", &[]), Variant::I4(0));
}
