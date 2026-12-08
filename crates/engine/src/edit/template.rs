use std::sync::Arc;
use xlcalc_core::address::CellAddr;
use xlcalc_formula::formula::Formula;
use xlcalc_model::workbook::template::*;
impl crate::Workbook {
    fn template_state(&self) -> Fingerprint {
        Fingerprint {
            sheets: self.model.sheets.len(),
            tables: self.model.tables.len(),
            keep_corners: self.model.session.keep_corners,
            file_load: self.model.file_load,
            separators: (
                self.model.locale.decimal_sep,
                self.model.locale.thousands_sep,
            ),
            names: self.model.names.epoch(),
            legacy: self.cmd.legacy_entry,
            function_host: self.calc.function_host.is_some(),
            sheets_sig: self.model.templates.state.sheets_sig,
        }
    }

    fn template_sync(&mut self) {
        let state = self.template_state();
        if state != self.model.templates.state {
            self.model.templates.drop_shapes();
            self.model.templates.state = state;
        }
    }

    pub(crate) fn template_note(&mut self, key: Option<&str>) {
        self.model.templates.last_key = key
            .filter(|k| self.model.templates.map.contains_key(*k))
            .map(str::to_string);
    }

    pub fn legacy_template_key(&self, addr: CellAddr) -> Option<String> {
        let key = self.model.templates.last_key.as_ref()?;
        let cached = self.model.templates.map.get(key)?;
        let fid = self.model.formula_at(addr)?;
        Arc::ptr_eq(cached, &self.model.formula(fid).formula).then(|| key.clone())
    }

    pub(crate) fn memo_get(&self, raw: &str) -> Option<String> {
        self.model.templates.memo.get(raw).cloned()
    }

    pub(crate) fn memo_put(&mut self, raw: String, key: String) {
        if self.model.templates.memo.len() >= MAX_SHAPES {
            self.model.templates.memo.clear();
        }
        self.model.templates.memo.insert(raw, key);
    }

    pub(crate) fn template_would_hit(&mut self, key: &str, host: CellAddr) -> bool {
        self.template_sync();
        self.model
            .templates
            .map
            .get(key)
            .is_some_and(|f| xlcalc_formula::edit_geom::copy_keeps_tree(&f.root, host))
    }

    pub(crate) fn template_key(&mut self, body: &str, host: CellAddr) -> Option<String> {
        if self.calc.options.no_template {
            return None;
        }
        self.template_sync();
        self.model.template_key(body, host)
    }

    pub(crate) fn template_get(&mut self, key: &str, host: CellAddr) -> Option<Arc<Formula>> {
        let f = self.model.templates.map.get(key)?.clone();
        if !xlcalc_formula::edit_geom::copy_keeps_tree(&f.root, host) {
            return None;
        }
        self.model.templates.hits += 1;
        if key.starts_with('\u{4}') {
            self.model.templates.call_hits += 1;
        }
        Some(f)
    }

    pub(crate) fn template_put(&mut self, key: String, f: &Arc<Formula>) {
        let ok = if key.starts_with('\u{4}') {
            call_subset(&f.root, 0) && f.dynamic.get().is_some()
        } else {
            xlcalc_formula::formula::classes::scalar_arithmetic(&f.root, 0)
                && f.dynamic.get() == Some(false)
        };
        if !ok || !sheet_pure(&f.root) || f.volatile {
            return;
        }
        if self.model.templates.map.len() >= MAX_SHAPES {
            self.model.templates.drop_shapes();
        }
        self.model.templates.map.insert(key, f.clone());
    }
}
