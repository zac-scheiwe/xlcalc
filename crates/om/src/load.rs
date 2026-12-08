use xlcalc::Workbook;
use xlcalc_xlsx::{FileLink, Package, ReadOptions, VbaPart};

pub struct Import {
    pub workbook: Workbook,

    pub opened_uncalculated: bool,

    pub warnings: Vec<String>,

    pub vba: Option<VbaPart>,

    pub sheet_code_names: Vec<(String, Option<String>)>,

    pub package: Package,

    pub ext_links: Vec<FileLink>,
}

pub fn import_bytes(bytes: Vec<u8>) -> Result<Import, String> {
    let loaded = xlcalc_xlsx::read(bytes, &ReadOptions::default())?;
    let mut warnings = loaded.warnings;
    let mut l = Workbook::from_model(loaded.built);
    l.adopt_pivots(|m| xlcalc_xlsx::adopt_pivots(m, &loaded.deferred, &mut warnings));
    xlcalc_commands::load::finish(&mut l);
    let sheet_name = |wb: &Workbook, id| {
        wb.model()
            .sheet(id)
            .map_or_else(String::new, |s| s.name.to_string())
    };
    for (sheet, e) in &l.refused_data_tables {
        warnings.push(format!(
            "{}: data table: {e}",
            sheet_name(&l.workbook, *sheet)
        ));
    }
    for sheet in &l.unfiltered {
        warnings.push(format!(
            "{}: the autoFilter is not installed",
            sheet_name(&l.workbook, *sheet)
        ));
    }
    Ok(Import {
        workbook: l.workbook,
        opened_uncalculated: l.opened_uncalculated,
        warnings,
        vba: loaded.vba,
        sheet_code_names: loaded.sheet_code_names,
        package: loaded.package,
        ext_links: loaded.ext_links,
    })
}

pub fn import_file(path: &std::path::Path) -> Result<Import, String> {
    let bytes = std::fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?;
    import_bytes(bytes)
}
