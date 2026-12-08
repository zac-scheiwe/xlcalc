#[cfg(test)]
mod tests {
    use crate::Workbook;
    use xlcalc_core::address::{CellAddr, Rect};

    #[test]
    fn a_creation_scope_enters_its_block_in_order() {
        let mut wb = Workbook::new();
        let s = wb.book().model.sheet_at(0).id;
        let a = |r, c| CellAddr::new(s, r, c);
        wb.set_input(a(0, 0), "=1").unwrap();
        wb.set_input(a(1, 0), "=2").unwrap();
        assert_eq!(wb.debug_chain(), "A2 A1");
        wb.creating_formulas(|wb| {
            wb.set_input(a(0, 1), "=3").unwrap();
            wb.creating_formulas(|wb| wb.set_input(a(1, 1), "=4").unwrap());
            wb.set_input(a(2, 1), "=5").unwrap();
        });
        assert_eq!(wb.debug_chain(), "B1 B2 B3 A2 A1");

        wb.creating_formulas(|wb| {
            wb.set_input(a(0, 0), "=6").unwrap();
            wb.set_input(a(0, 2), "=7").unwrap();
        });
        assert_eq!(wb.debug_chain(), "A1 C1 B1 B2 B3 A2");
    }

    #[test]
    fn a_restored_totals_row_enters_left_column_first() {
        let mut wb = Workbook::new();
        let s = wb.book().model.sheet_at(0).id;
        let a = |r, c| CellAddr::new(s, r, c);
        for (c, head) in ["x", "y", "z"].into_iter().enumerate() {
            wb.set_input(a(0, c as u32), head).unwrap();
            wb.set_input(a(1, c as u32), "1").unwrap();
        }
        wb.add_table("T", s, Rect::new(0, 0, 1, 2)).unwrap();
        wb.set_table_totals("T", true).unwrap();
        for c in [2, 0, 1] {
            wb.set_input(a(2, c), "=NOW()").unwrap();
        }
        wb.set_table_totals("T", false).unwrap();
        wb.set_table_totals("T", true).unwrap();
        assert_eq!(wb.debug_chain(), "A3 B3 C3");
    }

    #[test]
    fn a_fill_enters_its_copies_in_order() {
        let mut wb = Workbook::new();
        let s = wb.book().model.sheet_at(0).id;
        let a = |r, c| CellAddr::new(s, r, c);
        wb.set_input(a(0, 0), "=ROW()").unwrap();
        wb.fill(s, Rect::new(0, 0, 0, 0), Rect::new(1, 0, 3, 0))
            .unwrap();
        assert_eq!(wb.debug_chain(), "A2 A3 A4 A1");
    }

    #[derive(Default)]
    struct Reference {
        map: std::collections::BTreeMap<i64, u32>,
        seq: std::collections::HashMap<u32, i64>,
        next_new: i64,
    }

    const G: i64 = xlcalc_calc::workbook::chain::GAP;

    impl Reference {
        fn holds(&self, k: i64, g: u32) -> bool {
            self.seq.get(&g) == Some(&k)
        }
        fn next(&mut self, key: i64) -> Option<i64> {
            loop {
                let (&k, &g) = self.map.range(key + 1..).next()?;
                if self.holds(k, g) {
                    return Some(k);
                }
                self.map.remove(&k);
            }
        }
        fn add(&mut self, fid: u32) {
            let key = self.next_new;
            self.next_new -= G;
            self.seq.insert(fid, key);
            self.map.insert(key, fid);
        }
        fn move_to_top(&mut self, fid: u32) {
            let old = self.seq[&fid];
            self.map.remove(&old);
            let key = self.next_new;
            self.next_new -= G;
            self.seq.insert(fid, key);
            self.map.insert(key, fid);
        }
        fn reset(&mut self, ids: &[u32]) {
            self.map.clear();
            for (r, &f) in ids.iter().enumerate() {
                let k = (r as i64 + 1) * G;
                self.seq.insert(f, k);
                self.map.insert(k, f);
            }
            self.next_new = -G;
        }
        fn before(&mut self, prec: u32, fid: u32) {
            if fid == prec || !self.seq.contains_key(&prec) {
                return;
            }
            let own = self.seq[&fid];
            let old = self.seq[&prec];
            if old < own {
                return;
            }
            let prev = loop {
                match self.map.range(..own).next_back().map(|(&k, &g)| (k, g)) {
                    None => break None,
                    Some((k, g)) if self.holds(k, g) => break Some(k),
                    Some((k, _)) => {
                        self.map.remove(&k);
                    }
                }
            };
            let key = match prev {
                Some(p) if own - p >= 2 => p + (own - p) / 2,
                Some(p) => {
                    self.spread(p);
                    let o = self.seq[&fid];
                    p + (o - p) / 2
                }
                None => own - G,
            };
            self.map.remove(&old);
            self.seq.insert(prec, key);
            self.map.insert(key, prec);
            if key <= self.next_new {
                self.next_new = key - G;
            }
        }
        fn after(&mut self, fid: u32, prec: u32) {
            if fid == prec || !self.seq.contains_key(&prec) {
                return;
            }
            let p = self.seq[&prec];
            let own = self.seq[&fid];
            let next = self.next(p);
            if next == Some(own) {
                return;
            }
            let key = match next {
                None => p + G,
                Some(n) if n - p >= 2 => p + (n - p) / 2,
                Some(_) => {
                    self.spread(p);
                    let n = self.next(p).unwrap_or(p + 2 * G);
                    p + (n - p) / 2
                }
            };
            self.map.remove(&own);
            self.seq.insert(fid, key);
            self.map.insert(key, fid);
        }
        fn spread(&mut self, p: i64) {
            let mut n = 2usize;
            loop {
                let mut run: Vec<(i64, u32)> = Vec::new();
                let mut stale = Vec::new();
                for (&k, &g) in self.map.range(p..) {
                    if run.len() == n {
                        break;
                    }
                    if self.holds(k, g) {
                        run.push((k, g));
                    } else {
                        stale.push(k);
                    }
                }
                for k in stale {
                    self.map.remove(&k);
                }
                let last = run.last().map_or(p, |r| r.0);
                let end = match self.next(last) {
                    Some(e) => e,
                    None => last + G * (run.len() as i64 + 1),
                };
                let len = run.len() as i64 + 1;
                if run.len() < n || end - p > len * len * 4 {
                    let step = ((end - p) / len).max(1);
                    for (k, _) in &run {
                        self.map.remove(k);
                    }
                    for (i, &(_, g)) in run.iter().enumerate() {
                        let key = p + i as i64 * step;
                        self.seq.insert(g, key);
                        self.map.insert(key, g);
                    }
                    return;
                }
                n *= 2;
            }
        }

        fn order(&self) -> Vec<u32> {
            self.map
                .iter()
                .filter(|(&k, &g)| self.holds(k, g))
                .map(|(_, &g)| g)
                .collect()
        }
    }

    #[test]
    fn chain_map_matches_the_plain_btree_chain() {
        use xlcalc_model::workbook::CalcMode;
        let mut rng = 0x9e3779b97f4a7c15u64;
        let mut next = move |m: usize| {
            rng ^= rng << 13;
            rng ^= rng >> 7;
            rng ^= rng << 17;
            (rng % m as u64) as usize
        };
        for round in 0..60 {
            let mut wb = Workbook::new();
            wb.set_mode(CalcMode::Manual);
            let s = wb.book().model.sheet_at(0).id;
            let mut rf = Reference {
                next_new: wb.book().calc.state.next_new_seq,
                ..Default::default()
            };
            let mut rows = 0u32;
            let mut live: Vec<(u32, u32)> = Vec::new();
            let steps = 40 + next(160);
            for step in 0..steps {
                let n = live.len();
                let op = if n < 3 { 0 } else { next(12) };
                match op {
                    0 | 1 => {
                        let a = CellAddr::new(s, rows, 0);
                        rows += 1;
                        wb.set_input(a, "=1").unwrap();
                        let fid = wb.book().model.formula_at(a).unwrap();
                        rf.add(fid);
                        live.push((a.row, fid));
                    }
                    2 => {
                        let i = next(n);
                        let (row, _) = live.swap_remove(i);
                        let fid = wb
                            .book()
                            .model
                            .formula_at(CellAddr::new(s, row, 0))
                            .unwrap();
                        wb.set_input(CellAddr::new(s, row, 0), "").unwrap();
                        assert!(wb
                            .book()
                            .model
                            .formula_at(CellAddr::new(s, row, 0))
                            .is_none());
                        rf.seq.remove(&fid);
                    }
                    3..=7 => {
                        let last = live
                            .iter()
                            .map(|&(_, f)| f)
                            .max_by_key(|&f| wb.book().model.hot(f).seq)
                            .unwrap();
                        let prec = if next(3) > 0 { last } else { live[next(n)].1 };
                        let fid = live[next(n)].1;
                        wb.book_mut().chain_after(fid, prec);
                        rf.after(fid, prec);
                    }
                    8 | 9 => {
                        let (prec, fid) = (live[next(n)].1, live[next(n)].1);
                        wb.book_mut().chain_before(prec, fid);
                        rf.before(prec, fid);
                    }
                    10 => {
                        let fid = live[next(n)].1;
                        wb.book_mut().chain_to_top(fid);
                        rf.move_to_top(fid);
                    }
                    _ => {
                        let mut ids: Vec<u32> = live.iter().map(|&(_, f)| f).collect();
                        for i in (1..ids.len()).rev() {
                            ids.swap(i, next(i + 1));
                        }
                        wb.book_mut().chain_reset(&ids);
                        rf.reset(&ids);
                    }
                }

                for &(_, f) in &live {
                    assert_eq!(
                        wb.book().model.hot(f).seq,
                        rf.seq[&f],
                        "round {round} step {step} op {op}"
                    );
                }
                assert_eq!(
                    wb.book().calc.state.next_new_seq,
                    rf.next_new,
                    "round {round} step {step}"
                );
                let got: Vec<u32> = wb
                    .book()
                    .calc
                    .state
                    .chain
                    .iter()
                    .filter(|(&k, &g)| wb.book().chain_holds(k, g))
                    .map(|(_, &g)| g)
                    .collect();
                assert_eq!(got, rf.order(), "round {round} step {step} op {op}");

                if step % 7 == 0 {
                    for &(_, f) in live.iter().take(5) {
                        let k = wb.book().model.hot(f).seq;
                        assert_eq!(wb.book_mut().chain_next(k), rf.next(k));
                    }
                }
            }
        }
    }
}
