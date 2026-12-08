use crate::workbook::Model;
use std::sync::Arc;
use xlcalc_core::address::CellAddr;
use xlcalc_formula::formula::{map_node, Formula, Node};
use xlcalc_formula::formula_print::HostDisplay;
impl Model {
    pub fn copy_struct_cols(
        &self,
        root: &Node,
        from: CellAddr,
        to: CellAddr,
        keep_implicit: bool,
    ) -> Node {
        let delta = to.col as i64 - from.col as i64;
        if delta == 0 {
            return root.clone();
        }
        xlcalc_formula::formula::map_node(root, &mut |n| match n {
            Node::StructRef {
                table,
                implicit,
                spec,
            } => {
                let (a, b) = spec.cols.as_ref()?;
                if spec.range || a != b || (keep_implicit && *implicit) {
                    return None;
                }
                let t = self.table_by_name(table)?;

                if keep_implicit
                    && (t.sheet != from.sheet || from.col < t.rect.c0 || from.col > t.rect.c1)
                {
                    return None;
                }
                let i = t.column_index(a)? as i64;

                let j = i + delta;
                if j < 0 || j >= t.columns.len() as i64 {
                    return None;
                }
                let j = j as usize;
                let name = t.columns[j].clone();
                let mut spec = spec.clone();
                spec.cols = Some((name.clone(), name));
                Some(Node::StructRef {
                    table: table.clone(),
                    implicit: *implicit,
                    spec,
                })
            }
            _ => None,
        })
    }
}
impl Model {
    pub fn rewrite_nodes(
        &mut self,
        hd: Option<&HostDisplay>,
        f: &mut dyn FnMut(&Node, CellAddr) -> Option<Node>,
    ) -> bool {
        self.rewrite_nodes_if(hd, None, f)
    }

    pub fn rewrite_nodes_if(
        &mut self,
        hd: Option<&HostDisplay>,
        may: Option<&dyn Fn(&Node) -> bool>,
        f: &mut dyn FnMut(&Node, CellAddr) -> Option<Node>,
    ) -> bool {
        let mut any = false;
        let ids: Vec<_> = self.formula_ids().collect();

        let mut may_change: rustc_hash::FxHashMap<usize, bool> = Default::default();
        for fid in ids {
            let (host, formula) = {
                let c = self.formula(fid);
                (c.addr, c.formula.clone())
            };
            if let Some(may) = may {
                let hit = *may_change
                    .entry(Arc::as_ptr(&formula) as usize)
                    .or_insert_with(|| {
                        let mut hit = false;
                        xlcalc_formula::formula::walk(&formula.root, &mut |n| hit |= may(n));
                        hit
                    });
                if !hit {
                    continue;
                }
            }
            let mut changed = false;
            let root = map_node(&formula.root, &mut |n| {
                let r = f(n, host);
                changed |= r.is_some();
                r
            });
            if changed {
                any = true;
                let text = self.print_node(hd, &root, host);
                let mut c = self.formula_mut(fid);
                c.formula = Arc::new(Formula {
                    root,
                    volatile: formula.volatile,
                    dynamic: formula.dynamic.clone(),
                    summary: Default::default(),
                });
                c.set_text(text);
            }
        }
        for ti in 0..self.tables.len() {
            for k in 0..self.tables[ti].calc_snap.len() {
                let formula = self.tables[ti].calc_snap[k].1.clone();
                let host = CellAddr::new(
                    self.tables[ti].sheet,
                    self.tables[ti].rect.r0,
                    self.tables[ti].rect.c0,
                );
                let mut changed = false;
                let root = map_node(&formula.root, &mut |n| {
                    let r = f(n, host);
                    changed |= r.is_some();
                    r
                });
                if changed {
                    self.tables[ti].calc_snap[k].1 = Arc::new(Formula {
                        root,
                        volatile: formula.volatile,
                        dynamic: formula.dynamic.clone(),
                        summary: Default::default(),
                    });
                }
            }
        }
        let names: Vec<_> = self.names.iter().cloned().collect();
        for mut def in names {
            let host = def.host();
            let mut changed = false;
            let root = map_node(&def.formula.root, &mut |n| {
                let r = f(n, host);
                changed |= r.is_some();
                r
            });
            if changed {
                any = true;
                def.refers_to = self.print_node(hd, &root, host);
                def.refresh_info();
                def.formula = Arc::new(Formula {
                    root,
                    volatile: def.formula.volatile,
                    dynamic: def.formula.dynamic.clone(),
                    summary: Default::default(),
                });
                self.names.insert(def);
            }
        }
        any
    }
}
