use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::workbook::CalcOptions;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::style::Style;
use xlcalc_model::workbook::ext::{ExtName, ExtSheetData};
use xlcalc_model::workbook::tables::TableId;
use xlcalc_model::workbook::{CalcMode, Model, RecalcReport};

pub struct SettingsEdit<'a> {
    model: &'a mut Model,
    options: &'a mut CalcOptions,
}
impl SettingsEdit<'_> {
    pub fn set_threads(&mut self, threads: usize) {
        self.model.set_threads(threads);
    }

    pub fn set_multi_threaded(&mut self, on: bool) {
        self.model.set_multi_threaded(on);
    }

    pub fn set_force_full(&mut self, on: bool) {
        self.model.set_force_full(on);
    }

    pub fn options(&mut self) -> &mut CalcOptions {
        self.options
    }
}

pub struct NamesEdit<'a> {
    model: &'a mut Model,
}
impl NamesEdit<'_> {
    pub fn set_visible(&mut self, key: &str, scope: Option<SheetId>, visible: bool) {
        self.model.set_name_visible(key, scope, visible);
    }

    pub fn set_macro_type(&mut self, key: &str, scope: Option<SheetId>, t: Option<i32>) {
        self.model.set_name_macro_type(key, scope, t);
    }

    pub fn set_notes(
        &mut self,
        key: &str,
        scope: Option<SheetId>,
        comment: Option<String>,
        shortcut: Option<String>,
    ) {
        self.model.set_name_notes(key, scope, comment, shortcut);
    }

    pub fn delete_hidden(&mut self, key: &str) -> bool {
        self.model.delete_hidden_name(key)
    }

    pub fn note_dot_notation(&mut self, text: &str) {
        self.model.note_dot_notation_name(text);
    }
}

type Touched = (SheetId, Rect, Vec<(CellAddr, Arc<str>)>);

pub struct FormatsEdit<'a> {
    model: &'a mut Model,

    touched: Vec<Touched>,

    global: bool,
}
impl FormatsEdit<'_> {
    pub fn apply_style_with(&mut self, sheet: SheetId, rect: Rect, f: &dyn Fn(&Style) -> Style) {
        let before = self.model.number_formats_of_constants(sheet, rect);
        self.touched.push((sheet, rect, before));
        self.model.apply_style_with(sheet, rect, f);
    }

    pub fn move_pairs(&mut self, pairs: &[(CellAddr, CellAddr)]) {
        for (_, to) in pairs {
            let r = Rect::cell(to.row, to.col);
            let before = self.model.number_formats_of_constants(to.sheet, r);
            self.touched.push((to.sheet, r, before));
        }
        self.model.fmt_move_pairs(pairs);
    }

    pub fn register_number_format(&mut self, code: &str) {
        self.model.register_number_format(code);
    }

    pub fn restyle_named(&mut self, name: &str, old: &Style, new: &Style) {
        self.global = true;
        self.model.restyle_named(name, old, new);
    }

    pub fn reset_named_style(&mut self, old: &Style) {
        self.global = true;
        self.model.reset_named_style(old);
    }

    pub fn set_normal_style(&mut self, s: Style, zoom: &dyn Fn(SheetId) -> f64) {
        self.global = true;
        self.model.set_normal_style(s, zoom);
    }

    pub fn set_base_style(&mut self, s: Style) {
        self.global = true;
        self.model.set_base_style(s);
    }

    pub fn cfv_format_made(&mut self, sheet: SheetId, id: u32) {
        self.model.cfv_format_made(sheet, id);
    }

    pub fn set_contents_protected(&mut self, sheet: SheetId, on: bool) {
        self.model.set_contents_protected(sheet, on);
    }
}

pub struct TablesEdit<'a> {
    model: &'a mut Model,
}
impl TablesEdit<'_> {
    pub fn set_style(&mut self, id: TableId, style: Option<String>) -> bool {
        self.model.set_table_look(id, |t| t.style = style)
    }

    pub fn set_emptied(&mut self, id: TableId) -> bool {
        self.model.set_table_look(id, |t| t.emptied = true)
    }

    pub fn set_stripe(&mut self, id: TableId, idx: usize, on: bool) -> bool {
        self.model.set_table_look(id, |t| t.stripes[idx] = on)
    }

    pub fn set_comment(&mut self, id: TableId, text: String) -> bool {
        self.model.set_table_look(id, |t| t.comment = text)
    }

    pub fn filter_on(&mut self, id: TableId) -> bool {
        self.model.table_filter_on(id)
    }
}

pub struct RowsEdit<'a> {
    model: &'a mut Model,

    changed: Vec<(SheetId, u32)>,
}
impl RowsEdit<'_> {
    pub fn drop_range_filter(&mut self, sheet: SheetId) -> Vec<u32> {
        let model = &mut *self.model;
        let old: Vec<xlcalc_model::view::Filter> = model
            .view_mut(sheet)
            .filters
            .iter()
            .filter(|f| f.table.is_none() && !f.crit.is_empty())
            .cloned()
            .collect();
        let mut changed = Vec::new();
        for f in &old {
            if let Some(rect) = model.filter_rect(sheet, f) {
                let last = if f.total_row { rect.r1 - 1 } else { rect.r1 };
                let v = model.view_mut(sheet);
                for r in rect.r0 + 1..=last {
                    if v.hidden_rows.remove(&r) {
                        changed.push(r);
                    }
                }
            }
        }
        let v = model.view_mut(sheet);
        v.filters.retain(|f| f.table.is_some());

        if !old.is_empty() {
            v.fm = false;
        }
        self.changed.extend(changed.iter().map(|&r| (sheet, r)));
        changed
    }

    pub fn set_row_hidden(&mut self, sheet: SheetId, row: u32, hidden: bool) -> bool {
        let v = self.model.view_mut(sheet);
        let changed = if hidden {
            v.hidden_rows.insert(row)
        } else {
            v.hidden_rows.remove(&row)
        };
        if changed {
            self.changed.push((sheet, row));
        }
        changed
    }

    pub fn set_advanced_filter(&mut self, sheet: SheetId, list: Option<Rect>) {
        let v = self.model.view_mut(sheet);
        v.adv = list;
        v.fm = list.is_some();
    }
}

pub struct ExtEdit<'a> {
    model: &'a mut Model,
}
impl ExtEdit<'_> {
    pub fn link(&mut self, key: &str) -> usize {
        self.model.ext_link(key)
    }

    pub fn set_link(&mut self, link: usize, path: &str, open: bool) -> bool {
        self.model.ext_set_link(link, path, open)
    }

    pub fn set_fresh(&mut self, link: usize, fresh: bool) {
        self.model.ext_set_fresh(link, fresh);
    }

    pub fn store_data_quiet(&mut self, link: usize, data: Vec<ExtSheetData>) -> Vec<SheetId> {
        self.model.ext_store_data(link, data)
    }

    pub fn set_names_quiet(&mut self, link: usize, names: Vec<ExtName>) {
        self.model.ext_set_names_quiet(link, names);
    }
}

impl Workbook {
    pub fn settings_edit<R>(&mut self, f: impl FnOnce(&mut SettingsEdit) -> R) -> R {
        let mt = self.model.settings.multi_threaded;
        let r = f(&mut SettingsEdit {
            model: &mut self.model,
            options: &mut self.calc.options,
        });

        if self.model.settings.multi_threaded != mt {
            xlcalc_calc::mtr::merge_levels(&mut self.book_mut());
        }
        r
    }

    pub fn with_calc_mode<R>(&mut self, mode: CalcMode, f: impl FnOnce(&mut Workbook) -> R) -> R {
        let was = std::mem::replace(&mut self.model.settings.mode, mode);
        let r = f(self);
        self.model.settings.mode = was;
        r
    }

    pub fn names_edit<R>(&mut self, f: impl FnOnce(&mut NamesEdit) -> R) -> R {
        f(&mut NamesEdit {
            model: &mut self.model,
        })
    }

    pub fn formats_edit<R>(&mut self, f: impl FnOnce(&mut FormatsEdit) -> R) -> (R, RecalcReport) {
        let mut e = FormatsEdit {
            model: &mut self.model,
            touched: Vec::new(),
            global: false,
        };
        let r = f(&mut e);
        let (touched, global) = (e.touched, e.global);
        let mut report = RecalcReport::default();
        if !self.model.cellfmt.precision {
            return (r, report);
        }
        for (sheet, rect, before) in touched {
            let part = self.round_reformatted(sheet, rect, before);
            report.evaluations += part.evaluations;
            report.changed.extend(part.changed);
            for s in part.sheets {
                if !report.sheets.contains(&s) {
                    report.sheets.push(s);
                }
            }
        }
        if global {
            let part = self.dirty_all_formulas();
            report.evaluations += part.evaluations;
            report.changed.extend(part.changed);
            for s in part.sheets {
                if !report.sheets.contains(&s) {
                    report.sheets.push(s);
                }
            }
        }
        (r, report)
    }

    fn dirty_all_formulas(&mut self) -> RecalcReport {
        let fids: Vec<_> = self.model.formula_ids().collect();
        let auto = self.model.settings.mode == CalcMode::Automatic;
        self.with_calc_mode(CalcMode::Manual, |wb| {
            for fid in fids {
                calc::mark_dirty(&mut wb.book_mut(), fid);
            }
        });
        if auto {
            self.recalc_applied()
        } else {
            RecalcReport::default()
        }
    }

    pub fn tables_edit<R>(&mut self, f: impl FnOnce(&mut TablesEdit) -> R) -> R {
        f(&mut TablesEdit {
            model: &mut self.model,
        })
    }

    pub fn rows_edit<R>(&mut self, f: impl FnOnce(&mut RowsEdit) -> R) -> R {
        let mut e = RowsEdit {
            model: &mut self.model,
            changed: Vec::new(),
        };
        let r = f(&mut e);
        let mut changed = e.changed;
        changed.sort_unstable();
        changed.dedup();
        let mut i = 0;
        while i < changed.len() {
            let sheet = changed[i].0;
            let n = changed[i..].iter().take_while(|(s, _)| *s == sheet).count();
            let rows: Vec<u32> = changed[i..i + n].iter().map(|&(_, r)| r).collect();
            self.rows_visibility_changed(sheet, &rows);
            i += n;
        }
        r
    }

    pub fn ext_edit<R>(&mut self, f: impl FnOnce(&mut ExtEdit) -> R) -> R {
        f(&mut ExtEdit {
            model: &mut self.model,
        })
    }
}

impl Workbook {
    pub fn xlm_store(&mut self, addr: CellAddr, v: xlcalc_core::Value) {
        self.model.xlm_store(addr, v);
    }

    pub fn data_tables_overwritten(
        &mut self,
        sheet: SheetId,
        rect: Rect,
    ) -> Result<(), xlcalc_model::workbook::EditError> {
        self.model.data_tables_overwritten(sheet, rect)
    }

    pub fn recompute_used_range(&mut self, sheet: Option<SheetId>) {
        match sheet {
            Some(s) => self.model.recompute_used_range_of(s),
            None => self.model.recompute_used_range(),
        }
    }

    pub fn note_mp_error(&mut self) {
        self.cmd.math_error = true;
    }

    pub fn take_mp_error(&mut self) -> bool {
        std::mem::take(&mut self.cmd.math_error)
    }
}
