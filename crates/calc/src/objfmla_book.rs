use xlcalc_model::objfmla::*;

impl crate::host::BookRef<'_> {
    #[must_use]
    pub fn object_formula(&self, (sheet, spid): Obj, which: ObjFmla) -> Option<String> {
        let root = self.model.object_formulas.get(&(sheet, spid, which))?;
        Some(self.print_node(root, host(sheet)))
    }
}
