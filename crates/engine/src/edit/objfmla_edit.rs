use crate::workbook::Workbook;
use xlcalc_core::address::CellAddr;
use xlcalc_formula::formula::{Node, SheetRef};
use xlcalc_model::evaluated::Evaluated;
use xlcalc_model::objfmla::{host, Obj, ObjFmla};

impl Workbook {
    pub fn object_formula_set(&mut self, (sheet, spid): Obj, which: ObjFmla, text: &str) {
        let key = (sheet, spid, which);
        match self.book().compile_formula(text, host(sheet)) {
            Ok(f) => self.model.object_formulas.insert(key, f.root),
            Err(_) => self.model.object_formulas.remove(&key),
        };
    }

    #[must_use]
    pub fn drawing_formula_put(&mut self, (sheet, spid): Obj, text: &str) -> bool {
        let key = (sheet, spid, ObjFmla::Drawing);
        if text.is_empty() {
            self.model.object_formulas.remove(&key);
            return true;
        }
        let body = text.strip_prefix('=').unwrap_or(text);
        let Some(root) = self.object_reference(body, host(sheet)) else {
            return false;
        };
        self.model.object_formulas.insert(key, root);
        true
    }

    fn object_reference(&self, body: &str, at: CellAddr) -> Option<Node> {
        if body.starts_with(' ') {
            return None;
        }

        let body = body.trim_end_matches(' ');
        let root = self.book().compile_formula(body, at).ok()?.root;
        let one_sheet = |s: &SheetRef| !matches!(s, SheetRef::Span(..) | SheetRef::Missing(_));
        let ok = match &root {
            Node::Ref(s, _) => one_sheet(s),
            Node::StructRef { .. } => true,
            Node::Name { .. } => matches!(
                self.book().evaluate_text(body, at),
                Evaluated::Ref(areas) if areas.len() == 1
            ),
            _ => false,
        };
        ok.then_some(root)
    }
}
