use crate::workbook::Workbook;
use xlcalc_core::address::CellAddr;
use xlcalc_formula::formula::Node;
use xlcalc_formula::formula_print::HostDisplay;
impl Workbook {
    pub(crate) fn rewrite_nodes(
        &mut self,
        f: &mut dyn FnMut(&Node, CellAddr) -> Option<Node>,
    ) -> bool {
        let hd = self.calc.host_display();
        self.model
            .rewrite_nodes(hd.as_ref().map(|f| f as &HostDisplay), f)
    }

    pub(crate) fn rewrite_nodes_if(
        &mut self,
        may: &dyn Fn(&Node) -> bool,
        f: &mut dyn FnMut(&Node, CellAddr) -> Option<Node>,
    ) -> bool {
        let hd = self.calc.host_display();
        let may = (!self.edit_options.no_retained_relink).then_some(may);
        self.model
            .rewrite_nodes_if(hd.as_ref().map(|f| f as &HostDisplay), may, f)
    }
}
