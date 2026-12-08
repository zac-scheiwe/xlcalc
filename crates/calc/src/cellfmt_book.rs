use xlcalc_model::cellfmt::*;
use xlcalc_model::ifmt_slots::NumberFormatTable;
impl crate::host::BookRef<'_> {
    pub fn cfv_number_format(&self, d: &xlcalc_model::cfv::Dxf) -> CfNumberFormat {
        if !d.mask.number_format {
            return CfNumberFormat::Unset;
        }
        match d.made.slot {
            Some(s) => match self.number_format_table().codes().get(s) {
                Some(c) => CfNumberFormat::Code(c.clone()),
                None => CfNumberFormat::Gone,
            },
            None => CfNumberFormat::Code(d.style.number_format.to_string()),
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn number_format_table(&self) -> NumberFormatTable {
        let mut t = NumberFormatTable::default();
        for code in &self.model.cellfmt.format_order {
            if !self.is_builtin_format(code) {
                t.slot(code);
            }
        }
        t
    }
}
impl crate::host::BookRef<'_> {
    pub fn is_builtin_format(&self, f: &str) -> bool {
        xlcalc_model::ifmt_slots::is_builtin(&self.model.cellfmt.slots, self.input_env().locale, f)
    }
}
impl crate::host::BookRef<'_> {
    pub fn format_in_table(&self, f: &str) -> bool {
        self.is_builtin_format(f)
            || self
                .model
                .doc()
                .style_table()
                .named
                .iter()
                .any(|s| *s.style.number_format == *f)
    }
}
