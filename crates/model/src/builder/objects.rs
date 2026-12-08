use super::ModelBuilder;
use crate::cfblock::Placed;
use crate::cfv::Dv;
use crate::hyperlink::Hyperlink;
use crate::sparkline::SparkGroup;
use crate::view::filterfile::RangeFilterFile;
use crate::view::ColWidth;
use crate::workbook::{EditError, Selection};
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::style::{Style, StyleTable};

impl ModelBuilder {
    fn need_sheet(&self, sheet: SheetId) -> Result<(), EditError> {
        self.model
            .sheet(sheet)
            .map(|_| ())
            .ok_or(EditError::NoSuchSheet)
    }

    pub fn style_table(&mut self, table: StyleTable) {
        self.model.doc.styles = table;
    }

    pub fn register_number_format(&mut self, code: &str) {
        self.model.register_number_format(code);
    }

    pub fn base_style(&mut self, s: Style) {
        self.model.set_base_style(s);
    }

    pub fn style_with(&mut self, sheet: SheetId, rect: Rect, f: &dyn Fn(&Style) -> Style) {
        self.model.set_style_with_run(sheet, rect, f, true);
    }

    pub fn number_format_stored(&mut self, sheet: SheetId, rect: Rect, code: &str) {
        let fmt = crate::cellfmt::stored_format(code);
        self.model.cellfmt.register_stored(&fmt);
        self.model
            .apply_style_with(sheet, rect, &|s: &Style| s.with_number_format(&fmt));
    }

    pub fn row_style(&mut self, sheet: SheetId, row: u32, style: &Style) {
        self.model.load_row_style(sheet, row, style);
    }

    pub fn row_height_h8(&mut self, sheet: SheetId, row: u32, h8: u32) {
        self.model.doc.set_row_h8(sheet, row, h8);
    }

    pub fn standard_col_px(&mut self, sheet: SheetId, px: u32) {
        let d = self.model.digit_px();
        self.model.doc.set_sheet_standard_px(sheet, px, d);
    }

    pub fn base_col_width(&mut self, sheet: SheetId, cch: u32) {
        let d = self.model.digit_px();
        self.model.doc.set_sheet_base_col_width(sheet, cch, d);
    }

    pub fn default_columns(&mut self, sheet: SheetId, cols: u32, px: u32, user: bool) {
        let d = self.model.digit_px();
        self.model
            .doc
            .load_default_columns(sheet, cols, px, user, d);
    }

    pub fn column_record(&mut self, sheet: SheetId, c0: u32, c1: u32, w: ColWidth, hidden: bool) {
        let d = self.model.digit_px();
        self.model
            .doc
            .set_column_record(sheet, c0, c1, w, hidden, d);
    }

    pub fn hide_row(&mut self, sheet: SheetId, row: u32) -> Result<(), EditError> {
        self.need_sheet(sheet)?;
        if row >= xlcalc_core::address::MAX_ROWS {
            return Ok(());
        }
        self.model.doc.view_touch_row(sheet, row);
        self.model.mark_rows(sheet, row, row, false);
        self.model.view_mut(sheet).hidden_rows.insert(row);
        Ok(())
    }

    pub fn merge(&mut self, sheet: SheetId, r: Rect) {
        if r.r0 != r.r1 || r.c0 != r.c1 {
            self.model
                .merges
                .retain(|(s, x)| !(*s == sheet && x.intersects(&r)));
            self.model.merges.push((sheet, r));
        }
    }

    pub fn data_validation(&mut self, sheet: SheetId, dv: Dv) {
        self.model.doc.cfv_sheet_mut(sheet).dvs.push(dv);
    }

    pub fn conditional_formats(&mut self, sheet: SheetId, mut rules: Vec<Placed>) {
        let mut made: Vec<_> = rules.iter_mut().map(|p| &mut p.rule.dxf).collect();
        made.sort_by_key(|d| d.made.stamp);
        let mut formatted = Vec::new();
        for d in made {
            self.model.cellfmt.dxf_clock += 1;
            d.made.stamp = self.model.cellfmt.dxf_clock;
            if d.mask.number_format {
                self.model.register_number_format(&d.style.number_format);
                formatted.push(d);
            }
        }
        if !formatted.is_empty() {
            let loc = &self.model.locale;
            let mut table = crate::ifmt_slots::NumberFormatTable::default();
            for code in &self.model.cellfmt.format_order {
                if !crate::ifmt_slots::is_builtin(&self.model.cellfmt.slots, loc, code) {
                    table.slot(code);
                }
            }
            for d in formatted {
                let code = crate::cellfmt::stored_format(&d.style.number_format);
                d.made.slot = (code != "General"
                    && !crate::ifmt_slots::is_builtin(&self.model.cellfmt.slots, loc, &code))
                .then(|| table.slot(&code));
            }
        }
        let sh = self.model.doc.cfv_sheet_mut(sheet);
        let mut placed = sh.placed();
        let mut seq = placed.iter().map(|p| p.seq).max().unwrap_or(0);
        for mut p in rules {
            seq += 1;
            p.seq = seq;
            sh.next_id += 1;
            p.rule.id = sh.next_id;
            placed.push(p);
        }
        sh.set_placed(placed);

        sh.loaded = Some(sh.placed());
    }

    pub fn hyperlink(&mut self, sheet: SheetId, h: Hyperlink) -> u32 {
        self.model.doc.hyperlink_add(sheet, h)
    }

    pub fn note(
        &mut self,
        at: CellAddr,
        text: &str,
        author: &str,
        visible: bool,
        spid: u32,
    ) -> Option<u32> {
        let id = self.model.doc.note_load(at, text, author, visible, spid)?;
        self.model.keep_note_cell(at);
        Some(id)
    }

    pub fn sparkline_group(&mut self, sheet: SheetId, make: impl FnOnce(u32) -> SparkGroup) -> u32 {
        let id = self.model.doc.next_spark_id();
        self.model.doc.spark_groups_mut(sheet).push(make(id));
        id
    }

    pub fn outline_settings(&mut self, sheet: SheetId, above: bool, left: bool, styles: bool) {
        self.model
            .doc
            .set_outline_settings(sheet, above, left, styles);
    }

    pub fn outline_levels(&mut self, sheet: SheetId, rows: bool, at: u32, count: u32, level: u32) {
        self.model
            .doc
            .set_outline_levels(sheet, rows, at, count, level);
    }

    pub fn line_origin(&mut self, sheet: SheetId, rows: bool, idx: u32) {
        self.model.doc.set_line_origin(sheet, rows, idx, idx);
    }

    pub fn page_break(&mut self, sheet: SheetId, rows: bool, at: u32) {
        self.model.doc.add_page_break(sheet, rows, at);
    }

    pub fn selection(&mut self, sheet: SheetId, sel: Selection) -> Result<(), EditError> {
        self.need_sheet(sheet)?;
        let (r, c) = sel.active;
        let inside = |a: &Rect| {
            a.r1 < xlcalc_core::address::MAX_ROWS && a.c1 < xlcalc_core::address::MAX_COLS
        };
        if sel.areas.is_empty() || !sel.areas.iter().all(inside) || !sel.contains(r, c) {
            return Err(EditError::Compile("selection outside the grid".into()));
        }
        self.model.session.selection.insert(sheet, sel);
        self.model.notify_list_select(sheet, r, c);
        self.model.view_notify_sel(sheet, r, c);
        Ok(())
    }

    pub fn scenarios(&mut self, sheet: SheetId, s: crate::scenarios::SheetScenarios) {
        self.model.doc.set_scenarios(sheet, s);
    }

    pub fn range_filter(&mut self, sheet: SheetId, f: RangeFilterFile) {
        self.range_filters.push((sheet, f));
    }

    pub fn filter_mode(&mut self, sheet: SheetId) {
        self.filter_modes.push(sheet);
    }

    pub fn pivots(&mut self) -> &mut crate::workbook::pivot_data::Pivots {
        &mut self.model.doc.pivots
    }

    pub fn slicer_caches(&mut self) -> &mut Vec<crate::workbook::slicer_data::SlicerCache> {
        &mut self.model.doc.slicer_caches
    }

    pub fn slicer_file(&mut self, f: crate::workbook::slicer_data::SlicerFile) {
        self.slicer_files.push(f);
    }

    pub fn drawing(&mut self, sheet: SheetId, d: crate::drawing::SheetDrawing) {
        self.model.doc.set_drawing(sheet, d);
    }

    pub fn xlm_result(&mut self, addr: CellAddr, v: xlcalc_core::Value) {
        self.model.xlm_store(addr, v);
    }

    pub fn rich_text(
        &mut self,
        at: CellAddr,
        runs: &[(usize, usize, Option<crate::rich::RunFont>)],
        phonetic: Option<crate::rich::Phonetic>,
    ) {
        let text = self.model.rich_constant_text(at);
        self.model.doc.rich_load(text, at, runs, phonetic);
    }

    pub fn data_table(&mut self, spec: super::DataTableSpec) {
        self.data_tables.push(spec);
    }
}

impl ModelBuilder {
    pub fn ext_link(
        &mut self,
        key: &str,
        path: &str,
        sheets: Vec<crate::workbook::ext::ExtSheetData>,
        names: Vec<crate::workbook::ext::ExtName>,
        file_names: Vec<(String, Option<String>)>,
    ) {
        let l = self.model.ext_link(key);
        self.model.ext_set_link(l, path, false);
        self.model.ext_store_data(l, sheets);
        self.model.ext_store_names(l, names);
        self.model.ext_set_file_names(l, file_names);
    }

    pub fn mem_errors(&mut self, at: CellAddr, errors: Vec<(usize, xlcalc_core::XlError)>) {
        self.mem_errs.insert(at, errors);
    }
}
