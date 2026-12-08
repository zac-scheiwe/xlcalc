use xlcalc::Workbook;
use xlcalc_xlsx::{Package, ReadOptions, VbaPart};

pub struct Import {
    pub workbook: Workbook,
    pub opened_uncalculated: bool,
    pub warnings: Vec<String>,
    pub vba: Option<VbaPart>,
    pub package: Package,
}

pub fn import_with(bytes: Vec<u8>, opts: &ReadOptions) -> Result<Import, String> {
    let loaded = xlcalc_xlsx::read(bytes, opts)?;
    let mut warnings = loaded.warnings;
    let mut l = Workbook::from_model(loaded.built);
    l.adopt_pivots(|m| xlcalc_xlsx::adopt_pivots(m, &loaded.deferred, &mut warnings));
    xlcalc_commands::load::finish(&mut l);
    for (sheet, e) in &l.refused_data_tables {
        let name = l
            .workbook
            .model()
            .sheet(*sheet)
            .map_or("", |s| s.name.as_str());
        warnings.push(format!("{name}: data table: {e}"));
    }
    for sheet in &l.unfiltered {
        let name = l
            .workbook
            .model()
            .sheet(*sheet)
            .map_or("", |s| s.name.as_str());
        warnings.push(format!("{name}: the autoFilter is not installed"));
    }
    Ok(Import {
        workbook: l.workbook,
        opened_uncalculated: l.opened_uncalculated,
        warnings,
        vba: loaded.vba,
        package: loaded.package,
    })
}

pub fn import_bytes(bytes: Vec<u8>) -> Result<Import, String> {
    import_with(bytes, &ReadOptions::default())
}

pub fn import_file(path: &std::path::Path) -> Result<Import, String> {
    let bytes = std::fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?;
    import_bytes(bytes)
}

pub fn state_dump(wb: &Workbook) -> String {
    use std::fmt::Write;
    use xlcalc_core::address::CellAddr;
    let mut out = String::new();
    for s in wb.model().sheets() {
        let id = s.id;
        let _ = writeln!(out, "sheet {id:?} {}", s.name);
        let Some(used) = wb.model().used_range(id) else {
            continue;
        };
        for r in used.r0..=used.r1 {
            for c in used.c0..=used.c1 {
                let a = CellAddr::new(id, r, c);
                let f = wb.book().formula_text(a);
                let v = wb.book().value(a);
                if f.is_none() && matches!(v, xlcalc_core::Value::Blank) {
                    continue;
                }
                let _ = writeln!(
                    out,
                    "{} {:?} {:?} {:?} {:?}",
                    a.a1(),
                    v,
                    f,
                    wb.book().legacy_formula_text(a),
                    wb.model().number_format(a)
                );
            }
        }
    }
    let _ = writeln!(out, "chain {}", wb.debug_chain_keys());
    out.push_str(&wb.debug_formula_state());
    let _ = writeln!(out, "notices {:?}", wb.notices());
    let _ = writeln!(out, "load_pending {:?}", wb.book().load_pending());
    out
}
