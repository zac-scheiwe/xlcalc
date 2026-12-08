use crate::workbook::Workbook;
use rustc_hash::{FxHashMap, FxHashSet};
use xlcalc_calc::graph::{collect_precedents, DepGraph};
use xlcalc_calc::workbook::Settle;
use xlcalc_core::address::CellAddr;
use xlcalc_formula::formula::{walk, Node};
use xlcalc_model::workbook::{CalcMode, FormulaId};

const SHOWN: usize = 8;

#[derive(Default)]
struct Problems(Vec<String>);
impl Problems {
    fn add(&mut self, text: impl FnOnce() -> String) {
        if self.0.len() < SHOWN {
            self.0.push(text());
        }
    }
}

impl Workbook {
    pub fn check_invariants(&self) -> Result<(), String> {
        let mut hot = Problems::default();
        if let Some(m) = self.model.hot_mismatch() {
            hot.add(|| m);
        }

        for fid in self.model.formula_ids() {
            let h = self.model.hot(fid);
            if h.volatile() != self.calc.state.volatile.contains(&fid) {
                hot.add(|| {
                    format!(
                        "formula {fid}: volatile bit {} but {} the volatile set",
                        h.volatile(),
                        if h.volatile() { "not in" } else { "in" }
                    )
                });
            }
            let k = h.class();
            if k != 0 {
                let want = xlcalc_calc::volpre::class_byte(&self.model.formula(fid).formula);
                if k != want {
                    hot.add(|| format!("formula {fid}: class byte {k}, its tree's is {want}"));
                }
            }
        }
        let checks: [(&str, Problems); 7] = [
            ("hot", hot),
            ("graph", self.check_graph()),
            ("chain", self.check_chain()),
            ("dirty", self.check_dirty()),
            ("settle", self.check_settle()),
            ("tables", self.check_tables()),
            ("pivots", self.check_pivots()),
        ];
        let mut out = String::new();
        for (name, p) in checks {
            for line in p.0 {
                out.push_str(&format!("[{name}] {line}\n"));
            }
        }
        if out.is_empty() {
            Ok(())
        } else {
            Err(out)
        }
    }

    fn check_graph(&self) -> Problems {
        let mut p = Problems::default();
        let mut scratch = DepGraph::default();
        let mut volatile = FxHashSet::default();
        for fid in self.model.formula_ids() {
            let f = self.model.formula(fid);
            let want = collect_precedents(self.book(), &f.formula, f.addr);
            if want != f.precedents {
                p.add(|| {
                    format!(
                        "formula {fid} at {}: stored precedents {:?}, compiled references give {want:?}",
                        f.addr.a1(),
                        f.precedents
                    )
                });
            }
            scratch.add(fid, &want);
            if f.formula.volatile {
                volatile.insert(fid);
            }
        }
        let have = self.calc.graph.contents();
        let want = scratch.contents();
        for (k, fid) in want.difference(&have) {
            p.add(|| format!("graph lacks the registration {k} of formula {fid}"));
        }
        for (k, fid) in have.difference(&want) {
            p.add(|| {
                format!("graph holds the registration {k} of formula {fid}, not in its precedents")
            });
        }
        let set = &self.calc.state.volatile;
        for fid in volatile.difference(&set.iter().copied().collect()) {
            p.add(|| format!("volatile formula {fid} is not in the volatile set"));
        }
        for fid in set {
            if !volatile.contains(fid) {
                p.add(|| {
                    format!("the volatile set holds {fid}, which is not a live volatile formula")
                });
            }
        }
        p
    }

    fn check_chain(&self) -> Problems {
        let mut p = Problems::default();
        let mut holds: FxHashMap<FormulaId, usize> = FxHashMap::default();
        for (&k, &g) in self.calc.state.chain.iter() {
            if self.book().chain_holds(k, g) {
                *holds.entry(g).or_default() += 1;
            }
        }
        for fid in self.model.formula_ids() {
            match holds.remove(&fid).unwrap_or(0) {
                1 => {}
                0 => p.add(|| {
                    let f = self.model.formula(fid);
                    let fh = self.model.hot(fid);
                    format!(
                        "formula {fid} at {} (position {}) is not in the chain",
                        f.addr.a1(),
                        fh.seq
                    )
                }),
                n => p.add(|| format!("formula {fid} is in the chain {n} times")),
            }
        }
        for fid in holds.keys() {
            p.add(|| format!("the chain holds formula {fid}, which is not live"));
        }
        p
    }

    fn check_dirty(&self) -> Problems {
        let mut p = Problems::default();

        if self.model.settings.mode != CalcMode::Automatic {
            return p;
        }
        for fid in self.model.formula_ids() {
            if self.calc.settle(&self.model, fid) == Settle::Pending {
                let f = self.model.formula(fid);
                let fh = self.model.hot(fid);
                let st = &self.calc.state;
                p.add(|| {
                    format!(
                        "formula {fid} at {} is left pending in {:?} mode after an operation [{}] (dirty {} spill_src {} spill {:?} value {:?} volatile {}, in dirty_list {}, circular {}, spill_dirty {}, spill_kept {}, circular_pass {})",
                        f.addr.a1(),
                        self.model.settings.mode,
                        self.book().cell_text(fid),
                        fh.dirty,
                        fh.spill_src, f.spill, f.value,
                        f.formula.volatile,
                        st.dirty_list.contains(&fid),
                        st.circular.contains(&fid),
                        st.spill_dirty.contains(&fid),
                        fh.spill_kept,
                        fh.circular_pass
                    )
                });
            }
        }
        p
    }

    fn check_settle(&self) -> Problems {
        let mut p = Problems::default();
        for fid in self.model.formula_ids() {
            let f = self.model.formula(fid);
            let fh = self.model.hot(fid);
            let at = f.addr.a1();
            if self.calc.state.circular.contains(&fid)
                && !(fh.circular_pass != 0 && fh.circular_pass <= self.calc.state.pass)
            {
                p.add(|| {
                    format!(
                        "formula {fid} at {at} is a circular member, circular_pass {} (pass {})",
                        fh.circular_pass, self.calc.state.pass
                    )
                });
            }
            if fh.spill_kept && !(fh.dirty && fh.spill_src) {
                p.add(|| format!("formula {fid} at {at} is kept for #SPILL! but is not a dirty #SPILL! source"));
            }
        }
        p
    }

    fn check_tables(&self) -> Problems {
        let mut p = Problems::default();
        for fid in self.model.formula_ids() {
            let f = self.model.formula(fid);
            walk(&f.formula.root, &mut |n| {
                if let Node::StructRef { table, .. } = n {
                    if self.model.table_by_name(table).is_none() {
                        p.add(|| {
                            format!(
                                "formula {fid} at {} refers to the table {table:?}, which does not exist",
                                f.addr.a1()
                            )
                        });
                    }
                }
            });
        }
        p
    }

    fn check_pivots(&self) -> Problems {
        let mut p = Problems::default();
        for (t, lay) in self
            .model
            .doc()
            .pivots
            .tables
            .iter()
            .zip(&self.model.pivot_layouts)
        {
            let (Some(layout), Some(_)) = (&lay.layout, lay.written) else {
                continue;
            };
            let Some(origin) = lay.row0.checked_sub(layout.top) else {
                p.add(|| format!("pivot table {:?} starts above its page fields", t.name));
                continue;
            };
            for c in &layout.cells {
                let at = CellAddr::new(lay.sheet, origin + c.row, lay.col0 + c.col);
                let shown = self.model.value(at);
                if !shown.same_as(&c.value) {
                    p.add(|| {
                        format!(
                            "pivot table {:?}: the layout has {:?} at {}, the cell shows {shown:?}",
                            t.name,
                            c.value,
                            at.a1()
                        )
                    });
                }
            }
        }
        p
    }
}
