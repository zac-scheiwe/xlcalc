use xlcalc_core::address::{CellAddr, SheetId};
impl crate::host::BookRef<'_> {
    pub fn formula_text_r1c1(&self, addr: CellAddr) -> Option<String> {
        let (fid, host) = match self.model.formula_at(addr) {
            Some(f) => (f, addr),
            None => {
                let (f, _) = self.model.array_at(addr)?;
                (f, self.model.formula(f).addr)
            }
        };
        let root = &self.model.formula(fid).formula.root;
        if !xlcalc_formula::formula_print::printable(root) {
            return Some(String::new());
        }
        Some(format!("={}", self.print_node_r1c1(root, host)))
    }
}
impl crate::host::BookRef<'_> {
    pub fn display_text(&self, addr: CellAddr) -> String {
        self.model.shown_text_of(addr, self.value(addr))
    }
}
impl crate::host::BookRef<'_> {
    pub fn name_refers_to_r1c1(&self, def: &xlcalc_model::workbook::NameDef) -> String {
        let (r, c) = self.model.active_cell();
        let host = CellAddr::new(def.scope.unwrap_or(SheetId(0)), r, c);
        self.print_node_r1c1(&def.formula.root, host)
    }
}
impl crate::host::BookRef<'_> {
    pub fn number_in_text(&self, text: &str, locale: &xlcalc_core::locale::Locale) -> Option<f64> {
        let env = xlcalc_fnlib::coerce::ParseEnv {
            locale,
            date_system: self.model.settings.date_system,
            current_year: self.calc.state.current_year,
            iso_t: false,
        };
        xlcalc_fnlib::coerce::parse_number_text(text, env).map(|p| p.value)
    }
}
