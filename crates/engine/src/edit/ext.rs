use crate::workbook::Workbook;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::Value;
use xlcalc_formula::formula;
use xlcalc_formula::formula::{Node, SheetRef};
use xlcalc_model::workbook::ext::*;
use xlcalc_model::workbook::RecalcReport;

use xlcalc_formula::formula::EXT_BASE;
impl Workbook {
    pub fn ext_source_renamed_sheet(&mut self, link: usize, old: &str, new: &str) -> bool {
        let Some(ghost) = self.model.ext_ghost(link, old) else {
            return false;
        };
        if self.model.ext_ghost(link, new).is_some() {
            return false;
        }
        self.model.ext_lock().sheets[(ghost.0 - EXT_BASE) as usize].1 = new.to_string();

        let on = |s: &SheetRef| match s {
            SheetRef::Sheet(id) => *id == ghost,
            SheetRef::Span(a, b) => *a == ghost || *b == ghost,
            _ => false,
        };
        self.rewrite_nodes(&mut |n, _| match n {
            Node::Ref(s, _) | Node::DeadRef(s) if on(s) => Some(n.clone()),
            Node::Name { sheet: Some(s), .. } if on(s) => Some(n.clone()),
            _ => None,
        });
        true
    }
}
impl Workbook {
    pub fn ext_source_deleted_sheet(&mut self, link: usize, name: &str) -> bool {
        let Some(ghost) = self.model.ext_ghost(link, name) else {
            return false;
        };
        self.model.ext_lock().sheets[(ghost.0 - EXT_BASE) as usize].1 = "#REF".to_string();
        self.model.ext_sheets.retain(|s| s.id != ghost);
        let on = |s: &SheetRef| match s {
            SheetRef::Sheet(id) => *id == ghost,
            SheetRef::Span(a, b) => *a == ghost || *b == ghost,
            _ => false,
        };
        self.rewrite_nodes(&mut |n, _| match n {
            Node::Ref(s, _) | Node::DeadRef(s) if on(s) => Some(n.clone()),
            _ => None,
        });
        self.ext_dirty(vec![ghost]);
        true
    }

    pub fn ext_source_renamed_name(&mut self, link: usize, old: &str, new: &str) -> bool {
        let (old_key, new_key) = (old.to_uppercase(), new.to_uppercase());
        {
            let mut st = self.model.ext_lock();
            for (l, n) in st.names.iter_mut() {
                if *l == link && n.scope.is_none() && n.name.eq_ignore_ascii_case(old) {
                    n.name = new.to_string();
                }
            }
            for (l, n, s) in st.file_names.iter_mut() {
                if *l == link && s.is_none() && n.eq_ignore_ascii_case(old) {
                    *n = new.to_string();
                }
            }
        }
        let (key_text, display): (xlcalc_core::Text, xlcalc_core::Text) =
            (new_key.as_str().into(), new.into());

        let mut parts: Vec<SheetRef> = Vec::new();
        for f in self.model.formulas.iter().flatten() {
            formula::walk(&f.formula.root, &mut |n| {
                if let Node::Name { sheet: Some(s), .. } = n {
                    if !parts.contains(s) && self.model.ext_name_link(s) == Some(link) {
                        parts.push(s.clone());
                    }
                }
            });
        }
        let changed = self.rewrite_nodes(&mut |n, _| match n {
            Node::Name {
                key,
                sheet: Some(s),
                ..
            } if key.as_ref() == old_key.as_str() && parts.contains(s) => Some(Node::Name {
                key: key_text.clone(),
                display: display.clone(),
                sheet: Some(s.clone()),
            }),
            _ => None,
        });
        if changed {
            self.relink_and_recalc();
        }
        changed
    }
}
impl Workbook {
    pub fn ext_change_links(&mut self, links: &[usize], path: &str) {
        let mut parts: Vec<SheetRef> = Vec::new();
        for f in self.model.formulas.iter().flatten() {
            formula::walk(&f.formula.root, &mut |n| {
                if let Node::Name {
                    sheet: Some(s @ SheetRef::Missing(_)),
                    ..
                } = n
                {
                    if !parts.contains(s)
                        && self
                            .model
                            .ext_name_link(s)
                            .is_some_and(|l| links.contains(&l))
                    {
                        parts.push(s.clone());
                    }
                }
            });
        }
        {
            let mut st = self.model.ext_lock();
            for &li in links {
                let open = st.links.get(li).is_some_and(|l| l.open);
                if !open && !st.sheets.iter().any(|(l, n)| *l == li && n == "#REF") {
                    continue;
                }
                let Some(old) = st.links.get(li).cloned() else {
                    continue;
                };

                let kept = (0..st.links.len()).find(|&i| {
                    !links.contains(&i)
                        && !st.links[i].broken
                        && same_file(&st.links[i].path, &old.path)
                });
                let new = kept.unwrap_or_else(|| {
                    st.links.push(old);
                    st.links.len() - 1
                });
                for (l, n) in st.sheets.iter_mut() {
                    if *l == li && n == "#REF" {
                        *l = new;
                    }
                }
            }
        }
        for &li in links {
            self.model.ext_set_link(li, path, false);
        }
        if parts.is_empty() {
            return;
        }
        let to = SheetRef::Missing(path.into());
        self.rewrite_nodes(&mut |n, _| match n {
            Node::Name {
                key,
                display,
                sheet: Some(s),
            } if parts.contains(s) => Some(Node::Name {
                key: key.clone(),
                display: display.clone(),
                sheet: Some(to.clone()),
            }),
            _ => None,
        });
    }
}
impl Workbook {
    pub fn ext_rename_link(&mut self, link: usize, path: &str) -> bool {
        let used = self.model.ext_used_links().contains(&link);
        let mut st = self.model.ext_lock();
        let Some(l) = st.links.get_mut(link) else {
            return false;
        };
        if l.path == path {
            return false;
        }
        let old = std::mem::replace(&mut l.path, path.to_string());

        if used {
            st.rename_slot(&old, path);
        }
        true
    }
}
impl Workbook {
    pub fn ext_set_data(&mut self, link: usize, data: Vec<ExtSheetData>) -> RecalcReport {
        let changed = self.model.ext_store_data(link, data);
        if changed.is_empty() {
            return RecalcReport::default();
        }
        self.ext_dirty(changed)
    }

    pub fn ext_reopened(&mut self) -> RecalcReport {
        self.ext_dirty_with(Vec::new(), true)
    }

    fn ext_dirty(&mut self, changed: Vec<SheetId>) -> RecalcReport {
        self.ext_dirty_with(changed, false)
    }

    fn ext_dirty_with(&mut self, changed: Vec<SheetId>, all_refs: bool) -> RecalcReport {
        let auto = self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic;
        let mark = self.notices().len();
        let report = self.command(Command::Calculate, |wb| {
            let all = Rect::new(0, 0, MAX_ROWS - 1, MAX_COLS - 1);
            for id in changed {
                calc::rect_changed(&mut wb.book_mut(), id, all);
            }

            let ids: Vec<_> = wb.model.formula_ids().collect();
            for fid in ids {
                let mut named = false;
                formula::walk(&wb.model.formula(fid).formula.root, &mut |n| match n {
                    Node::Name { sheet: Some(s), .. } => {
                        named |= wb.model.ext_name_link(s).is_some()
                    }
                    Node::Ref(s, _) if all_refs => named |= wb.model.ext_ref_sheet(s),
                    _ => {}
                });
                if named {
                    calc::mark_dirty(&mut wb.book_mut(), fid);
                }
            }
            if auto {
                wb.recalc_run()
            } else {
                RecalcReport::default()
            }
        });

        if !auto {
            self.notices_mut().truncate(mark);
        }
        report
    }

    pub fn ext_break(&mut self, link: usize) -> RecalcReport {
        let mut hit: Vec<CellAddr> = Vec::new();
        for f in self.model.formulas.iter().flatten() {
            let mut used = std::collections::BTreeSet::new();
            formula::walk(&f.formula.root, &mut |n| match n {
                Node::Ref(s, _) | Node::DeadRef(s) => self.model.ext_note(s, &mut used),
                Node::Name { sheet: Some(s), .. } => self.model.ext_note(s, &mut used),
                _ => {}
            });
            if used.contains(&link) {
                hit.push(f.addr);
            }
        }
        if let Some(l) = self.model.ext_lock().links.get_mut(link) {
            l.broken = true;
        }
        let mut report = RecalcReport::default();

        self.calc.state.skip_volatile = true;
        self.calc.state.skip_host_volatile = true;
        for addr in hit {
            let v = match self.book().value(addr) {
                Value::Array(a) => a.data[0].clone(),
                v => v,
            };
            let r = self.set_value(addr, v);
            report.changed.extend(r.changed);
        }
        self.calc.state.skip_volatile = false;
        self.calc.state.skip_host_volatile = false;
        report
    }
}
impl Workbook {
    pub fn ext_set_names(&mut self, link: usize, names: Vec<ExtName>) -> bool {
        if !self.model.ext_store_names(link, names) {
            return false;
        }

        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
            self.full_recalc();
        }
        true
    }
}
impl Workbook {}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_model::drawing::Part;

    use xlcalc_parser::print::index_prefix_text;

    fn data(cells: &[(u32, u32, f64)]) -> Vec<ExtSheetData> {
        vec![ExtSheetData {
            name: "Data".into(),
            cells: cells
                .iter()
                .map(|&(r, c, v)| (r, c, Value::Number(v)))
                .collect(),
        }]
    }

    #[test]
    fn sheet_local_names_are_not_workbook_names() {
        let mut wb = Workbook::new();
        let l = wb.model.ext_link("src.xlsx");
        wb.model.ext_set_link(l, r"C:\d\src.xlsx", true);
        let global = ExtName::parse("gn", "[1]Data!$A$1").unwrap();
        let mut local = ExtName::parse("loc", "[1]Data!$A$2").unwrap();
        local.scope = Some("Data".into());
        wb.model.ext_set_names_quiet(l, vec![global, local]);
        assert_eq!(wb.model.ext_name_scalar("src.xlsx", "gn"), Some(true));
        assert_eq!(wb.model.ext_name_scalar("src.xlsx", "loc"), None);
        let names = wb.model.ext_link_names();
        assert!(names.iter().any(|n| n.ends_with("!GN")), "{names:?}");
        assert!(names.iter().all(|n| !n.ends_with("!LOC")), "{names:?}");
    }

    #[test]
    fn names_snapshot_keeps_sheet_scope() {
        let mut wb = Workbook::new();
        let s = wb.model.active_sheet();
        let sheet = wb.model.sheet(s).unwrap().name.clone();
        wb.define_name("gn", "=1", None).unwrap();
        wb.define_name("loc", "=2", Some(s)).unwrap();
        let snap = wb.model.names_snapshot();
        let scope_of = |name: &str| {
            snap.iter()
                .find(|n| n.name.eq_ignore_ascii_case(name))
                .map(|n| n.scope.clone())
        };
        assert_eq!(scope_of("gn"), Some(None), "{snap:?}");
        assert_eq!(scope_of("loc"), Some(Some(sheet)), "{snap:?}");
    }

    fn with_source() -> (Workbook, usize) {
        let mut wb = Workbook::new();
        let name = |s: Option<&str>, n: &str| (s.map(String::from), n.to_string());
        wb.model.ext_set_open_books(vec![OpenBook {
            path: "src.xlsx".into(),
            sheets: vec!["Aa".into(), "Bb".into()],
            names: vec![
                name(None, "x"),
                name(Some("Bb"), "x"),
                name(Some("Bb"), "y"),
                name(Some("Aa"), "z"),
            ],
        }]);
        let l = wb.model.ext_link("src.xlsx");
        wb.model.ext_set_link(l, "src.xlsx", true);
        (wb, l)
    }

    #[test]
    fn names_of_an_open_source_bind_as_excel() {
        let (mut wb, _) = with_source();
        let s = wb.model.active_sheet();
        let cases = [
            ("=src.xlsx!x", "=src.xlsx!x"),
            ("=[src.xlsx]Bb!x", "=[src.xlsx]Bb!x"),
            ("=[src.xlsx]Aa!x", "=src.xlsx!x"),
            ("=src.xlsx!y", "=src.xlsx!y"),
            ("=src.xlsx!z", "=[src.xlsx]Aa!z"),
            ("=[src.xlsx]Bb!z", "=[src.xlsx]Bb!z"),
            ("=src.xlsx!none", "=src.xlsx!none"),
            ("=[src.xlsx]Aa!gone", "=[src.xlsx]Aa!gone"),
            ("=src.xlsx!gone", "=[src.xlsx]Aa!gone"),
        ];
        for (row, (typed, shown)) in (0u32..).zip(cases) {
            let at = CellAddr::new(s, row, 0);
            wb.set_formula(at, typed).unwrap();
            assert_eq!(wb.book().formula_text(at).unwrap(), shown, "{typed}");
        }

        let at = CellAddr::new(s, 20, 0);
        wb.set_legacy_input(at, "=src.xlsx!z").unwrap();
        assert_eq!(wb.book().formula_text(at).unwrap(), "=[src.xlsx]Aa!z");
    }

    #[test]
    fn link_table_lists_referred_names() {
        let (mut wb, l) = with_source();
        let mut local = ExtName::parse("x", "=Bb!$A$2").unwrap();
        local.scope = Some("Bb".into());
        let global = ExtName::parse("x", "=Aa!$A$1").unwrap();
        let mut unused = ExtName::parse("z", "=Aa!$A$3").unwrap();
        unused.scope = Some("Aa".into());
        wb.model
            .ext_set_names_quiet(l, vec![global.clone(), local.clone(), unused]);
        let s = wb.model.active_sheet();
        for (row, f) in (0u32..).zip(["=src.xlsx!x", "=[src.xlsx]Bb!x", "=src.xlsx!none"]) {
            wb.set_formula(CellAddr::new(s, row, 0), f).unwrap();
        }
        let entry = |name: &str, def: Option<ExtName>| ExtEntry {
            name: name.into(),
            sheet_id: None,
            def,
        };
        assert_eq!(
            wb.book().ext_link_table(l),
            vec![
                entry("none", None),
                entry("x", Some(local)),
                entry("x", Some(global)),
            ]
        );
    }

    #[test]
    fn link_table_lists_names_of_rules_and_charts() {
        let (mut wb, l) = with_source();
        let s = wb.model.active_sheet();
        let area = Rect::new(0, 0, 0, 0);
        let rule = xlcalc_model::cfv::CfRule {
            id: 0,
            kind: xlcalc_model::cfv::CfKind::Expression,
            stop: false,
            prio: 1,
            f1: Some("=src.xlsx!cfName".into()),
            f2: None,
            dxf: Default::default(),
        };
        wb.model
            .doc_mut()
            .cfv_sheet_mut(s)
            .add_rule(rule, vec![area]);
        wb.model
            .doc_mut()
            .cfv_sheet_mut(s)
            .dvs
            .push(xlcalc_model::cfv::Dv {
                applies: vec![area],
                kind: 7,
                alert: 1,
                op: 1,
                f1: Some("=src.xlsx!dvName".into()),
                f2: None,
                ignore_blank: true,
                dropdown: true,
                show_input: true,
                show_error: true,
                input_title: String::new(),
                input_message: String::new(),
                error_title: String::new(),
                error_message: String::new(),
            });
        let id = wb.add_shape(
            s,
            xlcalc_model::drawing::ShapeKind::Auto(1),
            "Chart",
            [0.0; 4],
        );
        let mut chart = xlcalc_model::drawing::Chart::new();
        chart.title_ref = Some(Part::External("[src.xlsx]Bb!y".into(), Vec::new()));
        for shape in &mut wb.model.doc_mut().drawing_mut(s).shapes {
            if shape.id == id {
                shape.chart = Some(chart.clone());
            }
        }
        let names: Vec<String> = wb
            .book()
            .ext_link_table(l)
            .into_iter()
            .map(|e| e.name)
            .collect();
        assert_eq!(names, ["cfName", "dvName", "y"]);
    }

    #[test]
    fn open_and_closed_links() {
        let mut wb = Workbook::new();
        let s = wb.model.active_sheet();
        let a = |r| CellAddr::new(s, r, 0);
        let l = wb.model.ext_link("src.xlsx");
        wb.model.ext_set_link(l, r"C:\d\src.xlsx", true);
        wb.ext_set_data(l, data(&[(0, 0, 5.0), (1, 0, 7.0)]));
        wb.set_formula(a(0), "=[src.xlsx]Data!A1+1").unwrap();
        wb.set_formula(a(1), "=SUMIF([src.xlsx]Data!A1:A2,\">5\")")
            .unwrap();
        assert_eq!(
            format!("{:?}", wb.book().value(a(0))),
            format!("{:?}", Value::Number(6.0))
        );
        assert_eq!(
            format!("{:?}", wb.book().value(a(1))),
            format!("{:?}", Value::Number(7.0))
        );
        assert_eq!(
            wb.book().formula_text(a(0)).unwrap(),
            "=[src.xlsx]Data!A1+1"
        );
        wb.ext_set_data(l, data(&[(0, 0, 9.0)]));
        assert_eq!(
            format!("{:?}", wb.book().value(a(0))),
            format!("{:?}", Value::Number(10.0))
        );
        wb.model.ext_set_link(l, r"C:\d\src.xlsx", false);
        assert_eq!(
            wb.book().formula_text(a(0)).unwrap(),
            r"='C:\d\[src.xlsx]Data'!A1+1"
        );
        wb.set_formula(a(2), r"='C:\d\[src.xlsx]Data'!A1").unwrap();
        assert_eq!(
            format!("{:?}", wb.book().value(a(2))),
            format!("{:?}", Value::Number(9.0))
        );
        wb.set_formula(a(3), "=[nosuch.xlsx]Data!A1").unwrap();
        assert_eq!(
            format!("{:?}", wb.book().value(a(3))),
            format!("{:?}", Value::Error(xlcalc_core::XlError::REF))
        );
        wb.ext_break(l);
        assert_eq!(wb.book().formula_text(a(0)), None);
    }

    #[test]
    fn link_quoting_as_shown_and_as_stored() {
        let mut wb = Workbook::new();
        let s = wb.model.active_sheet();
        let sheets = ["Data", "2019", "A1", "R1C1", "TRUE", "a-b", "1a", "x\u{b2}"];
        wb.model.ext_set_open_books(vec![OpenBook {
            path: "src.xlsx".into(),
            sheets: sheets.map(String::from).to_vec(),
            names: Vec::new(),
        }]);
        let cases = [
            ("Data", "[src.xlsx]Data", "[1]Data"),
            ("2019", "'[src.xlsx]2019'", "'[1]2019'"),
            ("A1", "[src.xlsx]A1", "[1]A1"),
            ("R1C1", "[src.xlsx]R1C1", "[1]R1C1"),
            ("TRUE", "[src.xlsx]TRUE", "[1]TRUE"),
            ("a-b", "'[src.xlsx]a-b'", "'[1]a-b'"),
            ("1a", "'[src.xlsx]1a'", "'[1]1a'"),
            ("x\u{b2}", "[src.xlsx]x\u{b2}", "[1]x\u{b2}"),
        ];
        for (row, (sheet, shown, stored)) in (0u32..).zip(cases) {
            let at = CellAddr::new(s, row, 0);
            wb.set_formula(at, &format!("='[src.xlsx]{sheet}'!A1"))
                .unwrap();
            let text = wb.book().formula_text(at).unwrap();
            assert_eq!(text, format!("={shown}!A1"));
            assert_eq!(wb.model.ext_file_indexes(&text), format!("={stored}!A1"));
        }
        assert_eq!(wb.model.ext_file_indexes("='src.xlsx'!nm"), "=[1]!nm");
        assert_eq!(index_prefix_text("[1]Data:2019"), "'[1]Data:2019'");
        assert_eq!(index_prefix_text("[1]Data:Two"), "[1]Data:Two");
    }
}
