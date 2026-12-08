use xlcalc_core::address::CellAddr;
use xlcalc_formula::formula::{Node, SheetRef};
use xlcalc_formula::formula_print::HostDisplay;
use xlcalc_formula::formula_print::PrintNames;
impl crate::workbook::Model {
    pub fn print_node(&self, hd: Option<&HostDisplay>, node: &Node, host: CellAddr) -> String {
        xlcalc_formula::formula_print::print_node(self, hd, node, host)
    }

    pub fn print_node_r1c1(&self, hd: Option<&HostDisplay>, node: &Node, host: CellAddr) -> String {
        xlcalc_formula::formula_print::print_node_r1c1(self, hd, node, host)
    }
}
impl crate::workbook::Model {
    pub fn sheet_texts(&self) -> SheetTexts<'_> {
        let texts = self
            .sheets
            .iter()
            .map(|s| (s.id, xlcalc_parser::print::sheet_name_text(&s.name)))
            .collect();
        SheetTexts { model: self, texts }
    }
}

pub struct SheetTexts<'a> {
    model: &'a crate::workbook::Model,
    texts: rustc_hash::FxHashMap<xlcalc_core::address::SheetId, String>,
}
impl SheetTexts<'_> {
    pub fn print_node(&self, hd: Option<&HostDisplay>, node: &Node, host: CellAddr) -> String {
        xlcalc_formula::formula_print::print_node(self, hd, node, host)
    }
}
impl PrintNames for SheetTexts<'_> {
    fn sheet_text(&self, id: xlcalc_core::address::SheetId) -> Option<String> {
        self.texts.get(&id).cloned()
    }
    fn push_sheet_text(&self, id: xlcalc_core::address::SheetId, out: &mut String) -> bool {
        self.texts.get(&id).map(|t| out.push_str(t)).is_some()
    }
    fn sheet_name(&self, id: xlcalc_core::address::SheetId) -> Option<String> {
        self.model.sheet_name(id)
    }
    fn sheet_is_macro(&self, id: xlcalc_core::address::SheetId) -> bool {
        self.model.sheet_is_macro(id)
    }
    fn sheet_position(&self, id: xlcalc_core::address::SheetId) -> Option<usize> {
        PrintNames::sheet_position(self.model, id)
    }
    fn ext_prefix(&self, id: xlcalc_core::address::SheetId) -> Option<String> {
        PrintNames::ext_prefix(self.model, id)
    }
    fn ext_span_prefix(
        &self,
        a: xlcalc_core::address::SheetId,
        b: xlcalc_core::address::SheetId,
    ) -> Option<String> {
        PrintNames::ext_span_prefix(self.model, a, b)
    }
    fn ext_name_prefix(&self, sheet: &SheetRef) -> Option<String> {
        PrintNames::ext_name_prefix(self.model, sheet)
    }
    fn name_text(&self, key: &str, host_sheet: xlcalc_core::address::SheetId) -> Option<String> {
        self.model.name_text(key, host_sheet)
    }
    fn is_book_level_name(&self, key: &str, id: xlcalc_core::address::SheetId) -> bool {
        self.model.is_book_level_name(key, id)
    }
    fn name_placeholder(&self, display: &str) -> Option<String> {
        self.model.name_placeholder(display)
    }
    fn table_display(&self, table: &str) -> Option<String> {
        self.model.table_display(table)
    }
    fn table_contains(
        &self,
        table: &str,
        sheet: xlcalc_core::address::SheetId,
        row: u32,
        col: u32,
    ) -> Option<bool> {
        self.model.table_contains(table, sheet, row, col)
    }
}
impl PrintNames for crate::workbook::Model {
    fn sheet_name(&self, id: xlcalc_core::address::SheetId) -> Option<String> {
        self.sheet(id).map(|s| s.name.clone())
    }
    fn sheet_is_macro(&self, id: xlcalc_core::address::SheetId) -> bool {
        self.sheet(id).is_some_and(|s| s.kind.is_macro())
    }
    fn sheet_position(&self, id: xlcalc_core::address::SheetId) -> Option<usize> {
        Self::sheet_position(self, id)
    }
    fn ext_prefix(&self, id: xlcalc_core::address::SheetId) -> Option<String> {
        Self::ext_prefix(self, id)
    }
    fn ext_span_prefix(
        &self,
        a: xlcalc_core::address::SheetId,
        b: xlcalc_core::address::SheetId,
    ) -> Option<String> {
        Self::ext_span_prefix(self, a, b)
    }
    fn ext_name_prefix(&self, sheet: &SheetRef) -> Option<String> {
        Self::ext_name_prefix(self, sheet)
    }
    fn name_text(&self, key: &str, host_sheet: xlcalc_core::address::SheetId) -> Option<String> {
        self.names
            .lookup(key, host_sheet)
            .map(|d| d.name.to_string())
    }
    fn is_book_level_name(&self, key: &str, id: xlcalc_core::address::SheetId) -> bool {
        self.sheet(id).is_some()
            && self.names.get(key, Some(id)).is_none()
            && !self.names.was_deleted(key, id)
            && self.names.get(key, None).is_some()
    }
    fn name_placeholder(&self, display: &str) -> Option<String> {
        self.names.placeholder(display).map(|p| p.to_string())
    }
    fn table_display(&self, table: &str) -> Option<String> {
        self.table_by_name(table).map(|t| t.disp.to_string())
    }
    fn table_contains(
        &self,
        table: &str,
        sheet: xlcalc_core::address::SheetId,
        row: u32,
        col: u32,
    ) -> Option<bool> {
        self.table_by_name(table)
            .map(|t| t.contains(sheet, row, col))
    }
}
