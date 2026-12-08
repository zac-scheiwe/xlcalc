use xlcalc_core::address::CellAddr;
use xlcalc_formula::formula::Node;
use xlcalc_formula::formula_print::HostDisplay;
use xlcalc_model::workbook::FormulaId;
impl<'a> crate::host::BookRef<'a> {
    pub fn print_node(self, node: &Node, host: CellAddr) -> String {
        let hd = self.calc.host_display();
        self.model
            .print_node(hd.as_ref().map(|f| f as &HostDisplay), node, host)
    }

    pub fn print_node_r1c1(self, node: &Node, host: CellAddr) -> String {
        let hd = self.calc.host_display();
        self.model
            .print_node_r1c1(hd.as_ref().map(|f| f as &HostDisplay), node, host)
    }

    pub fn cell_text(self, fid: FormulaId) -> std::borrow::Cow<'a, str> {
        let hd = self.calc.host_display();
        self.model
            .formula_text(fid, hd.as_ref().map(|f| f as &HostDisplay))
    }
}
