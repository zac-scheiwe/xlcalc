use crate::Workbook;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_model::workbook::Entry;

impl Workbook {
    pub fn state_dump(&mut self, sheets: &[SheetId]) -> String {
        let wb = self;
        let mut out = String::new();
        for &s in sheets {
            let mut cells: Vec<(u32, u32, String)> = wb
                .model
                .sheet(s)
                .unwrap()
                .cells
                .iter()
                .map(|(r, c, e)| {
                    let a = CellAddr::new(s, r, c);
                    let d = match e {
                        Entry::Formula(fid) => {
                            let f = wb.model.formula(*fid);
                            format!(
                                "F {} {:?} dirty={} {:?}",
                                wb.book().cell_text(*fid),
                                f.value,
                                wb.model.hot(*fid).dirty,
                                f.precedents
                            )
                        }
                        e => format!("{e:?}"),
                    };
                    (r, c, format!("{a:?} {d} fmt={:?}", wb.model.cell_style(a)))
                })
                .collect();
            cells.sort();
            for (_, _, d) in cells {
                out += &d;
                out.push('\n');
            }
            out += &format!("view {:?}\n", wb.model.views.get(&s));
            out += &format!("sheetdoc {:?}\n", wb.model.doc().sheet_doc(s));
            out += &format!("sel {:?}\n", wb.model.selection_of(s));
            out += &format!(
                "used {:?}\n",
                wb.model.sheet(s).unwrap().cells.sticky_bounds()
            );
        }
        let mut fm: Vec<String> = wb
            .model
            .cellfmt
            .map
            .iter()
            .map(|(k, v)| format!("{k:?} {v:?}"))
            .collect();
        fm.sort();
        out += &format!("{fm:?}\n");
        let mut rows: Vec<String> = wb
            .model
            .cellfmt
            .rows
            .iter()
            .map(|(k, v)| format!("{k:?} {v:?}"))
            .collect();
        rows.sort();
        out += &format!("{rows:?} {:?}\n", wb.model.cellfmt.row_marks);
        out += &format!("{}\n", wb.debug_chain_keys());
        for fid in wb.model.formula_ids() {
            let f = wb.model.formula(fid);
            out += &format!("{fid} {:?} seq {}\n", f.addr, wb.model.hot(fid).seq);
        }
        #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
        {
            out += &format!("{:?}\n", wb.calc.graph.contents());
            wb.check_graph_current();
        }
        out += &format!("{:?}\n", wb.notices());
        out
    }
}
