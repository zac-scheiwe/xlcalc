use crate::workbook::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_model::cfblock::*;
use xlcalc_model::cfv::{CfRule, SheetCfv};

use std::collections::HashMap;
impl Workbook {
    fn cfv_reanchored(
        &mut self,
        sheet: SheetId,
        source: Option<u32>,
        change: impl FnOnce(&mut SheetCfv),
    ) {
        let sh = self.model.doc_mut().cfv_sheet_mut(sheet);
        let before: HashMap<u32, (u32, u32)> =
            sh.rules.iter().map(|r| (r.id, sh.anchor(r.id))).collect();
        let of_source = source.and_then(|id| before.get(&id).copied());
        change(sh);
        let at = |c: (u32, u32)| CellAddr::new(sheet, c.0, c.1);
        let moved: Vec<(usize, CellAddr, CellAddr)> = sh
            .rules
            .iter()
            .enumerate()
            .filter_map(|(i, r)| {
                let from = before.get(&r.id).copied().or(of_source)?;
                let to = sh.anchor(r.id);
                (from != to).then(|| (i, at(from), at(to)))
            })
            .collect();
        for (i, from, to) in moved {
            let rule = &self.model.doc_mut().cfv_sheet_mut(sheet).rules[i];
            let f = [rule.f1.clone(), rule.f2.clone()].map(|f| {
                f.map(|t| match t.starts_with('=') {
                    true => self.book().cfv_retarget(&t, from, to).unwrap_or(t),
                    false => t,
                })
            });
            let rule = &mut self.model.doc_mut().cfv_sheet_mut(sheet).rules[i];
            [rule.f1, rule.f2] = f;
        }
    }

    pub fn cfv_clear_range(&mut self, sheet: SheetId, range: &[Rect]) {
        self.cfv_reanchored(sheet, None, |sh| sh.clear_range(range));
    }

    pub(crate) fn cfv_grow_block(&mut self, sheet: SheetId, id: u32, more: &[Rect]) {
        self.cfv_reanchored(sheet, None, |sh| sh.grow_block(id, more));
    }

    pub fn cfv_delete_rule_at(&mut self, sheet: SheetId, id: u32, scope: &[Rect]) {
        let mut pending = None;
        self.cfv_reanchored(sheet, Some(id), |sh| {
            pending = sh.delete_rule_at(id, scope);
        });
        if let Some(p) = pending {
            self.cfv_settle_merged(sheet, &p, scope);
        }
    }

    fn cfv_settle_merged(&mut self, sheet: SheetId, p: &Pending, scope: &[Rect]) {
        let from = p.block;
        let sh = self.model.doc_mut().cfv_sheet_mut(sheet);
        let placed = sh.placed();
        let of = |b: usize| -> Vec<Placed> {
            let rules = &sh.blocks[b].rules;
            rules
                .iter()
                .filter_map(|&x| placed.iter().find(|p| p.rule.id == x).cloned())
                .collect()
        };
        let mine = of(from);
        let others: Vec<(usize, Vec<Placed>)> = (0..sh.blocks.len())
            .filter(|&b| b != from)
            .map(|b| (b, of(b)))
            .collect();
        let to = others.into_iter().find(|(_, theirs)| {
            theirs.len() == mine.len()
                && theirs
                    .iter()
                    .zip(&mine)
                    .all(|(a, b)| a.rule.prio == b.rule.prio && self.cf_same_rule(sheet, a, b))
        });
        match to {
            Some((to, _)) => {
                self.cfv_reanchored(sheet, None, |sh| sh.merge_blocks(from, to, scope));
            }
            None => self.model.doc_mut().cfv_sheet_mut(sheet).settle(p),
        }
    }

    pub fn cfv_put_on_scope(
        &mut self,
        sheet: SheetId,
        id: u32,
        scope: &[Rect],
        old: Option<&CfRule>,
        change: impl FnOnce(&mut SheetCfv),
    ) {
        let mut pending = None;
        self.cfv_reanchored(sheet, Some(id), |sh| {
            pending = sh.put_on_scope(id, scope, old);
        });
        change(self.model.doc_mut().cfv_sheet_mut(sheet));
        if let Some(p) = pending {
            self.cfv_settle_merged(sheet, &p, scope);
        }
    }

    pub fn cfv_put_format(&mut self, sheet: SheetId, id: u32) {
        let scope = self.model.doc_mut().cfv_sheet_mut(sheet).areas(id).to_vec();
        self.cfv_put_on_scope(sheet, id, &scope, None, |_| {});
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use xlcalc_model::cfv::{CfKind, Dxf};

    fn rule(f: &str) -> CfRule {
        CfRule {
            id: 0,
            kind: CfKind::Expression,
            stop: true,
            prio: 0,
            f1: Some(f.into()),
            f2: None,
            dxf: Dxf::default(),
        }
    }

    fn r(r0: u32, c0: u32, r1: u32, c1: u32) -> Rect {
        Rect::new(r0, c0, r1, c1)
    }

    fn put(sh: &mut SheetCfv, id: u32, scope: &[Rect]) {
        if let Some(p) = sh.put_on_scope(id, scope, None) {
            sh.settle(&p);
        }
    }

    fn delete(sh: &mut SheetCfv, id: u32, scope: &[Rect]) {
        if let Some(p) = sh.delete_rule_at(id, scope) {
            sh.settle(&p);
        }
    }

    fn blocks(sh: &SheetCfv) -> Vec<(Vec<Rect>, Vec<u32>)> {
        sh.blocks
            .iter()
            .map(|b| (b.areas.clone(), b.rules.clone()))
            .collect()
    }

    #[test]
    fn a_block_with_an_equal_rule_array_takes_the_other() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let sh = wb.model.doc_mut().cfv_sheet_mut(s);
        let a = sh.add_on_range(rule("=1"), &[r(0, 0, 3, 0)]);
        let b = sh.add_on_range(rule("=2"), &[r(0, 0, 3, 0)]);
        wb.cfv_put_on_scope(s, a, &[r(1, 0, 1, 0)], None, |_| {});

        let sh = wb.model.doc_mut().cfv_sheet_mut(s);
        assert_eq!(blocks(sh), [(vec![r(0, 0, 3, 0)], vec![a, b])]);
        assert_eq!(sh.rules.len(), 2);

        wb.cfv_put_on_scope(s, a, &[r(1, 0, 1, 0)], None, |sh| sh.rules[0].stop = false);
        assert_eq!(wb.model.doc_mut().cfv_sheet_mut(s).blocks.len(), 2);
    }

    #[test]
    fn clearing_takes_the_common_cells_from_the_last_area_back() {
        let mut sh = SheetCfv::default();
        sh.add_on_range(rule("=1"), &[r(0, 0, 5, 0)]);
        sh.clear_range(&[r(1, 0, 1, 0), r(3, 0, 3, 0)]);
        assert_eq!(
            sh.blocks[0].areas,
            [r(0, 0, 0, 0), r(4, 0, 5, 0), r(2, 0, 2, 0)]
        );
    }

    #[test]
    fn a_put_on_its_own_cells_joins_the_areas_of_a_block() {
        let mut sh = SheetCfv::default();
        let a = sh.add_on_range(rule("=1"), &[r(0, 0, 0, 0)]);
        sh.set_applies_to(a, &[r(10, 0, 10, 0), r(9, 0, 9, 0)]);
        let scope = sh.areas(a).to_vec();
        put(&mut sh, a, &scope);
        assert_eq!(sh.areas(a), [r(9, 0, 10, 0)]);
    }

    #[test]
    fn the_next_priority_passes_over_those_that_wrapped() {
        let mut sh = SheetCfv::default();
        assert_eq!(sh.next_priority(), 1);
        sh.add_on_range(rule("=1"), &[r(0, 0, 0, 0)]);
        sh.rules[0].prio = i32::MAX;
        assert_eq!(sh.next_priority(), i32::MIN);
        sh.add_on_range(rule("=2"), &[r(1, 0, 1, 0)]);
        assert_eq!(sh.next_priority(), i32::MIN);
    }

    #[test]
    fn subtract_puts_further_pieces_last() {
        let mut v = vec![r(0, 0, 2, 2), r(5, 0, 5, 0)];
        subtract_ref(&mut v, &r(1, 1, 1, 1));
        assert_eq!(
            v,
            [
                r(0, 0, 0, 2),
                r(5, 0, 5, 0),
                r(2, 0, 2, 2),
                r(1, 0, 1, 0),
                r(1, 2, 1, 2)
            ]
        );
    }

    #[test]
    fn add_joins_the_block_on_the_same_areas_and_joins_new_areas() {
        let mut sh = SheetCfv::default();
        let a = sh.add_on_range(rule("=1"), &[r(0, 0, 0, 0), r(1, 0, 1, 0)]);
        assert_eq!(blocks(&sh), [(vec![r(0, 0, 1, 0)], vec![a])]);
        let b = sh.add_on_range(rule("=2"), &[r(0, 1, 0, 1)]);
        let c = sh.add_on_range(rule("=3"), &[r(0, 0, 1, 0)]);
        assert_eq!(
            blocks(&sh),
            [
                (vec![r(0, 0, 1, 0)], vec![a, c]),
                (vec![r(0, 1, 0, 1)], vec![b])
            ]
        );
    }

    #[test]
    fn range_change_moves_a_rule_between_blocks() {
        let mut sh = SheetCfv::default();
        let a = sh.add_on_range(rule("=1"), &[r(0, 0, 0, 0)]);
        let b = sh.add_on_range(rule("=2"), &[r(0, 0, 0, 0)]);
        sh.set_applies_to(a, &[r(2, 0, 2, 0)]);
        assert_eq!(
            blocks(&sh),
            [
                (vec![r(0, 0, 0, 0)], vec![b]),
                (vec![r(2, 0, 2, 0)], vec![a])
            ]
        );
        sh.set_applies_to(b, &[r(2, 0, 2, 0)]);
        assert_eq!(blocks(&sh), [(vec![r(2, 0, 2, 0)], vec![a, b])]);
    }

    #[test]
    fn deleting_one_rule_of_a_block_leaves_the_others_their_areas() {
        let mut sh = SheetCfv::default();
        let a = sh.add_on_range(rule("=1"), &[r(0, 0, 0, 1)]);
        let b = sh.add_on_range(rule("=2"), &[r(0, 0, 0, 1)]);
        delete(&mut sh, a, &[r(0, 0, 0, 0)]);
        assert_eq!(
            blocks(&sh),
            [
                (vec![r(0, 1, 0, 1)], vec![a]),
                (vec![r(0, 0, 0, 1)], vec![b])
            ]
        );

        delete(&mut sh, b, &[r(0, 0, 0, 1)]);
        assert_eq!(blocks(&sh), [(vec![r(0, 1, 0, 1)], vec![a])]);
        assert_eq!(sh.rules.len(), 1);
    }

    #[test]
    fn clear_drops_a_block_left_without_areas() {
        let mut sh = SheetCfv::default();
        let a = sh.add_on_range(rule("=1"), &[r(0, 0, 0, 0)]);
        let b = sh.add_on_range(rule("=2"), &[r(0, 0, 0, 1)]);
        sh.clear_range(&[r(0, 0, 0, 0)]);
        assert_eq!(blocks(&sh), [(vec![r(0, 1, 0, 1)], vec![b])]);
        assert_eq!(sh.rules.len(), 1);

        assert_eq!(sh.retired.iter().map(|r| r.id).collect::<Vec<_>>(), [a]);
    }

    #[test]
    fn a_cleared_formats_names_stay_in_use() {
        let mut wb = Workbook::new();
        let sheet = wb.model.sheets().next().map(|s| s.id).unwrap();
        let at = [r(0, 0, 0, 0)];
        wb.model
            .doc_mut()
            .cfv_sheet_mut(sheet)
            .add_on_range(rule("=used>0"), &at);
        assert_eq!(wb.book().cfv_retired_names(), []);
        wb.cfv_clear_range(sheet, &at);
        let name = wb.model.sheet(sheet).map(|s| s.name.to_string()).unwrap();
        assert_eq!(wb.book().cfv_retired_names(), [(name, "USED".to_string())]);
    }

    #[test]
    fn overlaps_are_cut_by_the_first_earlier_area() {
        let a = r(2, 2, 4, 4);

        assert_eq!(
            remove_overlap(&a, &r(2, 1, 6, 5)),
            [r(5, 2, 6, 4), r(2, 1, 6, 1), r(2, 5, 6, 5)]
        );
        assert_eq!(remove_overlap(&a, &r(0, 3, 3, 3)), [r(0, 3, 1, 3)]);
        assert_eq!(
            remove_overlap(&a, &r(3, 3, 5, 5)),
            [r(5, 3, 5, 4), r(3, 5, 5, 5)]
        );

        assert_eq!(
            remove_overlap(&a, &r(0, 2, 6, 6)),
            [r(2, 5, 4, 6), r(0, 2, 1, 6), r(5, 2, 6, 6)]
        );
        assert_eq!(
            remove_overlap(&a, &r(0, 0, 6, 4)),
            [r(2, 0, 4, 1), r(0, 0, 1, 4), r(5, 0, 6, 4)]
        );
        assert_eq!(
            remove_overlap(&a, &r(0, 3, 6, 3)),
            [r(0, 3, 1, 3), r(5, 3, 6, 3)]
        );
        assert_eq!(remove_overlap(&a, &r(0, 0, 6, 6)), []);
        assert_eq!(
            unique_cells(&[a, r(0, 0, 6, 6), r(0, 0, 0, 0)]),
            [a, r(0, 0, 0, 0)]
        );
        assert_eq!(
            unique_cells(&[r(0, 0, 1, 0), r(0, 0, 1, 1), r(1, 1, 1, 2)]),
            [r(0, 0, 1, 0), r(0, 1, 1, 1), r(1, 2, 1, 2)]
        );
    }

    #[test]
    fn a_put_through_part_of_a_block_leaves_the_old_rules_there() {
        let mut sh = SheetCfv::default();
        let a = sh.add_on_range(rule("=1"), &[r(0, 0, 0, 1)]);
        let b = sh.add_on_range(rule("=2"), &[r(0, 0, 0, 1)]);
        let c = sh.add_on_range(rule("=3"), &[r(1, 0, 1, 0)]);
        put(&mut sh, b, &[r(0, 0, 0, 1)]);
        assert_eq!(blocks(&sh)[0], (vec![r(0, 0, 0, 1)], vec![a, b]));
        put(&mut sh, b, &[r(0, 0, 0, 0)]);
        let (a2, b2) = (c + 1, c + 2);
        assert_eq!(
            blocks(&sh),
            [
                (vec![r(0, 1, 0, 1)], vec![a2, b2]),
                (vec![r(1, 0, 1, 0)], vec![c]),
                (vec![r(0, 0, 0, 1)], vec![a, b])
            ]
        );
        let listed: Vec<u32> = sh.rules.iter().map(|x| x.id).collect();
        assert_eq!(listed, [a, a2, b, b2, c]);

        put(&mut sh, c, &[r(1, 0, 2, 0)]);
        assert_eq!(blocks(&sh)[2], (vec![r(1, 0, 1, 0)], vec![c]));
    }

    #[test]
    fn rules_of_one_priority_list_as_the_binary_insert_leaves_them() {
        let mut sh = SheetCfv::default();
        let all = [r(0, 0, 0, 0)];
        let a = sh.add_rule_at(rule("=1"), 1, all.to_vec());
        let b = sh.add_rule_at(rule("=2"), 1, all.to_vec());
        assert_eq!(sh.listing(&all), [b, a]);
        let c = sh.add_rule_at(rule("=3"), 1, all.to_vec());
        assert_eq!(sh.listing(&all), [b, c, a]);
    }

    #[test]
    fn add_misses_an_identical_block_once_the_tree_has_levels() {
        let mut sh = SheetCfv::default();
        let cell = |i: u32| [r(i % 10, i / 10, i % 10, i / 10)];
        for i in 0..200 {
            sh.add_on_range(rule("=1"), &cell(i));
        }
        let missed = (0..200).find(|&i| {
            let before = sh.blocks.len();
            sh.add_on_range(rule("=2"), &cell(i));
            sh.blocks.len() > before
        });
        let missed = missed.expect("every block was found");

        assert_eq!(sh.listing(&cell(missed)).len(), 2);
    }
}
