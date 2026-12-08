use crate::workbook::Workbook;
use xlcalc_core::address::CellAddr;
use xlcalc_formula::formula::SheetRef;
use xlcalc_model::fileform::*;

fn has_xl(t: &str) -> bool {
    t.as_bytes().windows(3).any(|w| {
        w[0] == b'_' && w[1].eq_ignore_ascii_case(&b'x') && w[2].eq_ignore_ascii_case(&b'l')
    })
}

fn sheet_plain(model: &xlcalc_model::workbook::Model, id: xlcalc_core::address::SheetId) -> bool {
    id.0 < xlcalc_formula::formula::EXT_BASE && model.sheet(id).is_some_and(|s| !has_xl(&s.name))
}

struct HiddenScan<'a> {
    maybe: bool,

    plain: Vec<&'static str>,

    expect: Vec<std::borrow::Cow<'a, str>>,
    exact: bool,
}

impl HiddenScan<'_> {
    fn inert(&self) -> bool {
        !self.maybe && self.plain.is_empty()
    }
}

fn hidden_scan<'a>(
    model: &xlcalc_model::workbook::Model,
    root: &'a xlcalc_formula::formula::Node,
) -> HiddenScan<'a> {
    use xlcalc_formula::formula::Node;
    let mut maybe = false;
    let mut plain: Vec<&'static str> = Vec::new();

    let mut expect: Vec<std::borrow::Cow<'_, str>> = Vec::new();
    let mut exact = true;
    let plain_sheet = |r: &SheetRef| match r {
        SheetRef::Current | SheetRef::Own => true,
        SheetRef::Sheet(id) => sheet_plain(model, *id),
        SheetRef::Span(a, b) => sheet_plain(model, *a) && sheet_plain(model, *b),
        SheetRef::Missing(t) => !has_xl(t),
    };
    xlcalc_formula::formula::walk(root, &mut |n| match n {
        Node::Func { id, .. } => {
            let (prefixed, hidden_plain) = func_hidden_class(*id);
            maybe |= prefixed;
            if hidden_plain {
                plain.push(xlcalc_formula::meta::of(*id).name);
            }
            if let Some(t) = func_prefix_token(*id) {
                expect.push(t.into());
            }
        }

        Node::Name {
            key,
            display,
            sheet,
        } => {
            let odd = sheet.is_some() || key.contains("_XL") || has_xl(display);
            maybe |= odd;
            exact &= !odd;
        }
        Node::Let { names, .. } => {
            maybe = true;
            expect.push("_xlfn.LET".into());
            expect.extend(names.iter().map(|n| format!("_xlpm.{n}").into()));
        }
        Node::Lambda(def) => {
            maybe = true;
            expect.push("_xlfn.LAMBDA".into());
            expect.extend(def.params.iter().map(|n| format!("_xlpm.{n}").into()));
        }
        Node::Local { name, .. } => expect.push(format!("_xlpm.{name}").into()),
        Node::NamedCall { key, display, .. } => {
            maybe = true;
            exact &= !key.contains("_XL") && !has_xl(display);
        }
        Node::Call { .. } => maybe = true,
        Node::Spill(_) => {
            maybe = true;
            expect.push("_xlfn.ANCHORARRAY".into());
        }
        Node::Unary(xlcalc_parser::ast::UnaryOp::Implicit, _) => {
            maybe = true;
            expect.push("_xlfn.SINGLE".into());
        }
        Node::Ref(r, _) | Node::DeadRef(r) => exact &= plain_sheet(r),
        Node::StructRef { .. } | Node::Unsupported { .. } | Node::Unwritten => exact = false,
        _ => {}
    });
    HiddenScan {
        maybe,
        plain,
        expect,
        exact,
    }
}

impl Workbook {
    pub(crate) fn note_hidden_names(&mut self, fid: xlcalc_model::workbook::FormulaId) {
        let f = self.model.formula(fid);

        if !self.calc.options.no_fast_write
            && f.formula
                .summary
                .inert_flag(|| hidden_scan(&self.model, &f.formula.root).inert())
        {
            return;
        }
        let (formula, addr) = (f.formula.clone(), f.addr);
        self.note_hidden_in(&formula.root, Some(addr));
    }

    pub(crate) fn note_hidden_in(
        &mut self,
        root: &xlcalc_formula::formula::Node,
        host: Option<CellAddr>,
    ) {
        if host.is_some_and(|h| self.model.sheet(h.sheet).is_some_and(|s| s.kind.is_macro())) {
            return;
        }
        let HiddenScan {
            maybe,
            plain,
            expect,
            exact,
        } = hidden_scan(&self.model, root);
        for name in plain {
            self.model.names.note_hidden(&format!("_xlfn.{name}"));
        }
        if !maybe {
            return;
        }
        let known = exact && expect.iter().all(|t| self.model.names.has_hidden(t));

        if known && !cfg!(debug_assertions) {
            return;
        }
        let shown = self.book().print_node(
            root,
            host.unwrap_or(CellAddr::new(xlcalc_core::address::SheetId(0), 0, 0)),
        );

        let filed = if shown.len() > 1000 {
            xlcalc_stack::grow(64 << 20, || {
                xlcalc_model::fileform::to_file(&self.model, &shown, host)
            })
        } else {
            xlcalc_model::fileform::to_file(&self.model, &shown, host)
        };
        let toks = hidden_tokens(&filed);
        for t in toks {
            debug_assert!(
                !known || self.model.names.has_hidden(&t),
                "hidden token {t} not predicted for {filed}"
            );
            self.model.names.note_hidden(&t);
        }
    }
}
impl Workbook {}

#[cfg(test)]
mod tests {
    use super::*;

    fn ff(wb: &mut Workbook, cell: (u32, u32), input: &str) -> FileFormula {
        let s = wb.model.sheet_at(0).id;
        let a = CellAddr::new(s, cell.0, cell.1);
        wb.set_formula(a, input).unwrap();
        wb.book().file_formula(a).unwrap()
    }

    #[test]
    fn legacy_form_follows_range_formula() {
        let mut wb = Workbook::new();
        let f = ff(&mut wb, (0, 3), "=XLOOKUP(2,A1:A3,B1:B3)");
        assert_eq!(f.kind, FileFormulaKind::Plain);
        let f = ff(&mut wb, (1, 3), "=XLOOKUP(TRUE,A1:A3>1,B1:B3)");
        assert!(matches!(f.kind, FileFormulaKind::Dynamic { .. }));
        wb.define_name("Twice", "=LAMBDA(x,x*2)", None).unwrap();
        let f = ff(&mut wb, (2, 3), "=Twice(2)");
        assert!(matches!(f.kind, FileFormulaKind::Dynamic { .. }));
    }

    #[test]
    fn prefixes_and_kinds() {
        let mut wb = Workbook::new();
        let f = ff(&mut wb, (0, 0), "=SUM(B1:B3)");
        assert_eq!(f.text, "SUM(B1:B3)");
        assert_eq!(f.kind, FileFormulaKind::Plain);
        let f = ff(&mut wb, (0, 2), "=SEQUENCE(3)");
        assert_eq!(f.text, "_xlfn.SEQUENCE(3)");
        assert!(matches!(f.kind, FileFormulaKind::Dynamic { spill } if spill.r1 == 2));
        let f = ff(&mut wb, (5, 0), "=SORT(C1#)");
        assert_eq!(f.text, "_xlfn._xlws.SORT(_xlfn.ANCHORARRAY(C1))");
        let f = ff(&mut wb, (9, 0), "=LET(x,2,y,x+1,LAMBDA(z,z*y)(x))");
        assert_eq!(
            f.text,
            "_xlfn.LET(_xlpm.x,2,_xlpm.y,_xlpm.x+1,_xlfn.LAMBDA(_xlpm.z,_xlpm.z*_xlpm.y)(_xlpm.x))"
        );
        let f = ff(&mut wb, (10, 0), "=@B1:B3+1");
        assert_eq!(f.text, "B1:B3+1");
        assert_eq!(f.kind, FileFormulaKind::Plain);
        let f = ff(&mut wb, (11, 0), "=B1:B3+1");
        assert_eq!(f.text, "B1:B3+1");
        assert!(matches!(f.kind, FileFormulaKind::Dynamic { .. }));
    }

    #[test]
    fn flipped_and_unflipped_name_formulas_round_trip() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        wb.define_name("Rng", "=Sheet1!$B$1:$B$3", None).unwrap();
        let a = CellAddr::new(s, 0, 0);
        let b = CellAddr::new(s, 1, 0);

        wb.set_legacy_input(a, "=Rng+1").unwrap();
        let f = wb.book().file_formula(a).unwrap();
        assert_eq!(f.text, "Rng+1");
        assert_eq!(f.kind, FileFormulaKind::Plain);

        wb.set_formula(b, "=Rng+1").unwrap();
        let f = wb.book().file_formula(b).unwrap();
        assert_eq!(f.text, "Rng+1");
        assert!(matches!(f.kind, FileFormulaKind::Dynamic { .. }));
    }
}
