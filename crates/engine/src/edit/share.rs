use crate::workbook::Workbook;
use rustc_hash::FxHashMap;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;
use xlcalc_formula::edit_geom::{copy_keeps_tree, edit_refs, RefEdit};
use xlcalc_formula::formula::Node;
use xlcalc_formula::formula_print::pure;
use xlcalc_model::datatable::is_table_formula;

#[derive(Default)]
pub(crate) struct SharePlan {
    cells: Vec<(CellAddr, Option<Node>, Option<u32>)>,
}

fn order(a: CellAddr) -> (SheetId, u32, u32) {
    (a.sheet, a.row, a.col)
}

impl SharePlan {
    fn get(&self, to: CellAddr) -> Option<&(CellAddr, Option<Node>, Option<u32>)> {
        let k = order(to);
        self.cells
            .binary_search_by(|c| order(c.0).cmp(&k))
            .ok()
            .map(|i| &self.cells[i])
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Key {
    Share(u32),
    Cell(CellAddr),
}

pub(crate) fn same_tree(a: &Node, b: &Node) -> bool {
    match (a, b) {
        (Node::Lit(Value::Number(x)), Node::Lit(Value::Number(y))) => x.to_bits() == y.to_bits(),
        (Node::Ref(s1, c1), Node::Ref(s2, c2)) => s1 == s2 && c1 == c2,
        (Node::Unary(o1, x), Node::Unary(o2, y)) => o1 == o2 && same_tree(x, y),
        (Node::Percent(x), Node::Percent(y)) | (Node::Paren(x), Node::Paren(y)) => same_tree(x, y),
        (Node::Binary(o1, a1, b1), Node::Binary(o2, a2, b2)) => {
            o1 == o2 && same_tree(a1, a2) && same_tree(b1, b2)
        }
        (Node::Func { id: i1, args: x }, Node::Func { id: i2, args: y }) => {
            i1 == i2 && x.len() == y.len() && x.iter().zip(y).all(|(p, q)| same_tree(p, q))
        }
        _ => false,
    }
}
impl Workbook {
    pub(crate) fn copied_root(
        &self,
        root: &Node,
        from: CellAddr,
        to: CellAddr,
        fill: bool,
    ) -> (Node, bool) {
        let mut dead = false;
        let root = edit_refs(root, &mut |sh, cref| {
            let e = self.model.copy_ref_edit(sh, cref, from, to);
            dead |= matches!(e, RefEdit::Dead(_));
            e
        });
        (self.model.copy_struct_cols(&root, from, to, !fill), dead)
    }

    pub(crate) fn plan_shares(&self, pairs: &[(CellAddr, CellAddr)], fill: bool) -> SharePlan {
        let mut pairs: Vec<(CellAddr, CellAddr)> = pairs
            .iter()
            .copied()
            .filter(|(s, _)| {
                self.model.formula_at(*s).is_some_and(|fid| {
                    let f = self.model.formula(fid);
                    f.array.is_none() && !is_table_formula(&f.formula)
                })
            })
            .collect();
        if pairs.is_empty() {
            return SharePlan::default();
        }
        pairs.sort_by_key(|(_, d)| order(*d));
        let used: Vec<u32> = pairs
            .iter()
            .filter_map(|(s, _)| self.model.cold(self.model.formula_at(*s)?).share)
            .collect();
        let members = self.model.share_members(&used);
        let mut next = self.model.next_share;
        let mut cache: FxHashMap<Key, (Node, CellAddr, u32)> = FxHashMap::default();
        let mut plan = SharePlan {
            cells: Vec::with_capacity(pairs.len()),
        };
        let mut origin: FxHashMap<u32, u32> = FxHashMap::default();
        for (src, dst) in pairs {
            let src_fid = self.model.formula_at(src).unwrap();
            let f = self.model.formula(src_fid);
            let src_share = self.model.cold(src_fid).share;
            let shared = src_share.filter(|g| members.get(g).copied().unwrap_or(0) > 1);
            let key = shared.map_or(Key::Cell(src), Key::Share);

            if let (Key::Cell(_), Some((root, _, id))) = (key, cache.get(&key)) {
                if !self.calc.options.no_template
                    && same_tree(root, &f.formula.root)
                    && pure(&f.formula.root)
                    && copy_keeps_tree(&f.formula.root, dst)
                {
                    plan.cells.push((dst, None, Some(*id)));
                    continue;
                }
            }
            let (normal, _) = self.copied_root(&f.formula.root, src, dst, fill);
            if let Some((root, at, id)) = cache.get(&key) {
                let (cand, dead) = self.copied_root(root, *at, dst, fill);
                let same = match key {
                    Key::Share(_) => !dead,
                    Key::Cell(_) => {
                        same_tree(&cand, &normal)
                            || self.book().print_node(&cand, dst)
                                == self.book().print_node(&normal, dst)
                    }
                };
                if same {
                    let over = matches!(key, Key::Share(_)).then_some(cand);
                    plan.cells.push((dst, over, Some(*id)));
                    continue;
                }
            }
            next += 1;
            if let Some(g) = src_share {
                origin.insert(next, g);
            }
            cache.insert(key, (normal, dst, next));
            plan.cells.push((dst, None, Some(next)));
        }

        plan.cells.reverse();
        plan.cells.dedup_by_key(|c| order(c.0));
        plan.cells.reverse();

        let mut count: FxHashMap<u32, usize> = FxHashMap::default();
        for (_, _, id) in &plan.cells {
            *count.entry(id.unwrap()).or_default() += 1;
        }
        for (_, _, id) in &mut plan.cells {
            if count[&id.unwrap()] < 2 {
                *id = origin.get(&id.unwrap()).copied();
            }
        }
        plan
    }
}
impl Workbook {
    pub(crate) fn with_shares<T>(
        &mut self,
        pairs: &[(CellAddr, CellAddr)],
        fill: bool,
        body: impl FnOnce(&mut Workbook) -> T,
    ) -> T {
        if self.cmd.share_plan.is_some() {
            return body(self);
        }
        let plan = self.plan_shares(pairs, fill);
        self.model.next_share += plan.cells.len() as u32;
        self.cmd.share_plan = Some(plan);
        let r = body(self);
        self.cmd.share_plan = None;
        r
    }

    pub(crate) fn shared_root(&self, to: CellAddr) -> Option<Node> {
        self.cmd.share_plan.as_ref()?.get(to)?.1.clone()
    }

    pub(crate) fn note_share(&mut self, to: CellAddr) {
        let id = self
            .cmd
            .share_plan
            .as_ref()
            .and_then(|p| p.get(to))
            .and_then(|c| c.2);
        if let (Some(id), Some(fid)) = (id, self.model.formula_at(to)) {
            self.model.cold_mut(fid).share = Some(id);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_core::address::Rect;
    use xlcalc_model::workbook::CalcMode;

    #[test]
    fn share_members_agrees_with_the_full_count() {
        let mut wb = Workbook::new();
        let s = wb.add_sheet("S").unwrap();
        wb.set_mode(CalcMode::Manual);
        let at = |r, c| CellAddr::new(s, r, c);
        for r in 0..40u32 {
            wb.set_formula(at(r, 0), &format!("=B{}+1", r + 1)).unwrap();
        }

        wb.autofill(
            s,
            Rect::new(0, 0, 0, 0),
            Rect::new(0, 0, 9, 0),
            xlcalc_model::fillbase::FillType::Default,
        )
        .unwrap();
        wb.autofill(
            s,
            Rect::new(12, 0, 12, 0),
            Rect::new(12, 0, 14, 0),
            xlcalc_model::fillbase::FillType::Copy,
        )
        .unwrap();
        wb.copy_range(s, Rect::new(0, 0, 0, 0), at(3, 3)).unwrap();
        wb.copy_range(s, Rect::new(3, 3, 3, 3), at(20, 5)).unwrap();
        wb.copy_range(s, Rect::new(3, 3, 3, 3), at(21, 5)).unwrap();
        let mut ids: Vec<u32> = wb.model.cold.iter().filter_map(|f| f.share).collect();
        ids.sort_unstable();
        ids.dedup();
        assert!(!ids.is_empty());
        let mut subsets: Vec<Vec<u32>> = vec![ids.clone(), vec![], vec![u32::MAX]];
        for i in 0..ids.len() {
            subsets.push(vec![ids[i]]);
            subsets.push(ids[i..].to_vec());
        }
        for used in subsets {
            let fast = wb.model.share_members(&used);
            let mut full: FxHashMap<u32, usize> = used.iter().map(|&g| (g, 0)).collect();
            for f in wb.model.formula_ids() {
                if let Some(n) = wb.model.cold(f).share.and_then(|g| full.get_mut(&g)) {
                    *n += 1;
                }
            }
            for g in &used {
                assert_eq!(fast[g] > 1, full[g] > 1, "share {g}");
            }
        }
    }

    #[test]
    fn plan_shortcut_matches_general_plan() {
        let run = |no_template: bool| {
            let mut wb = Workbook::new();
            let s = wb.add_sheet("S").unwrap();
            wb.calc.options.no_template = no_template;
            let at = |r, c| CellAddr::new(s, r, c);
            wb.set_mode(CalcMode::Manual);
            for (i, text) in ["=A1+B$2*3", "=$A1+C1", "=SUM(A1:B2)", "=Z1+1"]
                .iter()
                .enumerate()
            {
                wb.set_formula(at(i as u32 * 20, 3), text).unwrap();
            }
            for i in 0..4u32 {
                let r = i * 20;
                let down = Rect::new(r, 3, r + 9, 3);
                wb.autofill(
                    s,
                    Rect::new(r, 3, r, 3),
                    down,
                    xlcalc_model::fillbase::FillType::Default,
                )
                .unwrap();
                let _ = wb.autofill(
                    s,
                    Rect::new(r, 3, r, 3),
                    Rect::new(r, 0, r, 3),
                    xlcalc_model::fillbase::FillType::Default,
                );
                let _ = wb.autofill(
                    s,
                    Rect::new(r, 3, r + 3, 3),
                    Rect::new(r, 3, r + 13, 3),
                    xlcalc_model::fillbase::FillType::Copy,
                );
            }
            let mut out: Vec<(CellAddr, String, Option<u32>)> = Vec::new();
            for fid in wb.model.formula_ids().collect::<Vec<_>>() {
                let c = wb.model.formula(fid);
                out.push((
                    c.addr,
                    wb.book().cell_text(fid).to_string(),
                    wb.model.cold(fid).share,
                ));
            }
            out.sort_by_key(|o| (o.0.row, o.0.col));
            out
        };
        assert_eq!(run(false), run(true));
    }

    #[test]
    fn plan_shortcut_matches_general_plan_randomized() {
        let texts = [
            "=A1*2+1",
            "=A1+B$2*3",
            "=$A1+C1",
            "=SUM(A1:B2)",
            "=Z1+1",
            "=A3-1",
            "=-B2%",
            "=($C$3+D4)*2",
        ];
        for seed in 1..=12u64 {
            let run = |no_template: bool| {
                let mut g = seed.wrapping_mul(0x9e37_79b9_7f4a_7c15);
                let mut next = |n: u32| {
                    g ^= g << 13;
                    g ^= g >> 7;
                    g ^= g << 17;
                    (g % n as u64) as u32
                };
                let mut wb = Workbook::new();
                let s = wb.add_sheet("S").unwrap();
                wb.calc.options.no_template = no_template;
                let at = |r, c| CellAddr::new(s, r, c);
                wb.set_mode(if seed % 2 == 0 {
                    CalcMode::Manual
                } else {
                    CalcMode::Automatic
                });
                for _ in 0..6 {
                    let (r, c) = (next(12) + 2, next(6) + 2);
                    let t = texts[next(texts.len() as u32) as usize];
                    wb.set_formula(at(r, c), t).unwrap();
                }
                for _ in 0..8 {
                    let (r, c) = (next(12) + 2, next(6) + 2);
                    let (h, w) = (next(2) + 1, next(2) + 1);
                    let src = Rect::new(r, c, r + h - 1, c + w - 1);
                    let n = next(6) + 1;
                    let ty = if next(2) == 0 {
                        xlcalc_model::fillbase::FillType::Default
                    } else {
                        xlcalc_model::fillbase::FillType::Copy
                    };
                    let _ = match next(6) {
                        0 => wb.autofill(
                            s,
                            src,
                            Rect {
                                r1: src.r1 + n,
                                ..src
                            },
                            ty,
                        ),
                        1 => wb.autofill(
                            s,
                            src,
                            Rect {
                                r0: src.r0.saturating_sub(n),
                                ..src
                            },
                            ty,
                        ),
                        2 => wb.autofill(
                            s,
                            src,
                            Rect {
                                c1: src.c1 + n,
                                ..src
                            },
                            ty,
                        ),
                        3 => wb.autofill(
                            s,
                            src,
                            Rect {
                                c0: src.c0.saturating_sub(n),
                                ..src
                            },
                            ty,
                        ),
                        4 => wb.fill(
                            s,
                            src,
                            Rect {
                                r1: src.r1 + n,
                                ..src
                            },
                        ),
                        _ => wb.copy_range(s, src, at(next(14), next(8))),
                    };
                }
                let mut out: Vec<(CellAddr, String, Option<u32>)> = Vec::new();
                for fid in wb.model.formula_ids().collect::<Vec<_>>() {
                    let c = wb.model.formula(fid);
                    out.push((
                        c.addr,
                        wb.book().cell_text(fid).to_string(),
                        wb.model.cold(fid).share,
                    ));
                }
                out.sort_by_key(|o| (o.0.row, o.0.col));
                out
            };
            assert_eq!(run(false), run(true), "seed {seed}");
        }
    }
}
