use crate::host::BookMut;
use std::collections::BTreeMap;
use xlcalc_model::workbook::FormulaId;

#[derive(Default)]
pub struct Creation {
    keys: Vec<i64>,

    resolved: usize,

    order: Vec<FormulaId>,

    fast: Option<Fast>,
    legacy: bool,
}

struct Fast {
    n0: i64,
    cap: usize,
    len: usize,

    flushed: usize,

    in_front: bool,
}
impl Fast {
    fn slot(&self, j: usize) -> i64 {
        self.n0 - (self.cap - 1 - j) as i64 * GAP
    }
}

pub struct ChainMap {
    map: BTreeMap<i64, FormulaId>,

    front: std::collections::VecDeque<(i64, FormulaId)>,

    bound: i64,

    pend: Vec<(i64, FormulaId)>,

    max: i64,

    laid: Option<(Vec<FormulaId>, u64)>,
}
impl Default for ChainMap {
    fn default() -> Self {
        ChainMap {
            map: BTreeMap::new(),
            front: Default::default(),
            bound: i64::MAX,
            pend: Vec::new(),
            max: i64::MIN,
            laid: None,
        }
    }
}
impl ChainMap {
    pub fn iter(&self) -> impl Iterator<Item = (&i64, &FormulaId)> {
        self.front
            .iter()
            .map(|e| (&e.0, &e.1))
            .chain(self.map.iter())
            .chain(self.pend.iter().map(|e| (&e.0, &e.1)))
    }
}

pub const GAP: i64 = 1 << 24;
impl crate::host::BookRef<'_> {
    pub fn chain_order(
        &self,
        spilling: &rustc_hash::FxHashSet<FormulaId>,
        shifted: &xlcalc_model::workbook::FidSet,
        mt: bool,
    ) -> (Vec<FormulaId>, bool) {
        let fast = !self.calc.options.no_chain_fast;
        if fast {
            if let Some(ids) = self.chain_laid() {
                let group = |g: FormulaId| {
                    (!spilling.contains(&g)) as usize * 2 + !(mt && shifted.contains(&g)) as usize
                };
                let first = ids.first().map_or(0, |&g| group(g));
                if ids.iter().all(|&g| group(g) == first) {
                    return (ids.to_vec(), true);
                }
                let mut groups: [Vec<FormulaId>; 4] = Default::default();
                for &g in ids {
                    groups[group(g)].push(g);
                }
                return (groups.into_iter().flatten().collect(), true);
            }
        }
        let live = self.model.formulas.iter().filter(|f| f.is_some()).count();
        if fast {
            let mut seen = vec![false; self.model.formulas.len()];

            let mut groups: [Vec<FormulaId>; 4] = Default::default();
            let mut n = 0;
            let mut sound = true;
            for (&k, &g) in self.calc.state.chain.iter() {
                if !self.chain_holds(k, g) {
                    continue;
                }
                if std::mem::replace(&mut seen[g as usize], true) {
                    sound = false;
                    break;
                }
                n += 1;
                let key =
                    (!spilling.contains(&g)) as usize * 2 + !(mt && shifted.contains(&g)) as usize;
                groups[key].push(g);
            }
            if sound && n == live {
                let mut ids = Vec::with_capacity(live);
                for g in groups {
                    ids.extend(g);
                }
                return (ids, true);
            }
        }
        let mut ids: Vec<FormulaId> = self.model.formula_ids().collect();
        ids.sort_by_cached_key(|&f| {
            (
                !spilling.contains(&f),
                !(mt && shifted.contains(&f)),
                self.model.hot(f).seq,
            )
        });
        (ids, false)
    }

    pub fn chain_laid(&self) -> Option<&[FormulaId]> {
        let c = &self.calc.state.chain;
        let (ids, frees) = c.laid.as_ref()?;
        (*frees == self.calc.state.frees
            && c.pend.is_empty()
            && c.front.is_empty()
            && !ids.is_empty()
            && c.max == ids.len() as i64 * GAP
            && self.calc.state.next_new_seq == -GAP)
            .then_some(ids.as_slice())
    }

    pub fn chain_is_laid_out(&self, ids: &[FormulaId]) -> bool {
        let c = &self.calc.state.chain;
        !ids.is_empty()
            && c.pend.is_empty()
            && c.front.is_empty()
            && c.map.len() == ids.len()
            && c.max == ids.len() as i64 * GAP
            && self.calc.state.next_new_seq == -GAP
            && c.map
                .iter()
                .zip(ids)
                .enumerate()
                .all(|(rank, ((&k, &g), &f))| {
                    g == f && k == (rank as i64 + 1) * GAP && self.model.hot(f).seq == k
                })
    }

    pub fn fast_region(&self) -> Option<(i64, i64)> {
        let f = self.calc.state.creation.as_ref()?.fast.as_ref()?;
        Some((f.slot(0), f.n0))
    }

    #[inline]
    pub fn chain_holds(&self, key: i64, fid: FormulaId) -> bool {
        self.model
            .hot
            .get(fid as usize)
            .is_some_and(|h| h.live && h.seq == key)
    }
}
impl BookMut<'_> {
    #[inline]
    pub fn fast_region(&self) -> Option<(i64, i64)> {
        self.book().fast_region()
    }

    fn chain_flush(&mut self) {
        self.front_merge(0);
        if self.calc.state.chain.pend.is_empty() {
            return;
        }
        let pend = std::mem::take(&mut self.calc.state.chain.pend);
        self.calc.state.chain.laid = None;
        if pend.len() * 8 >= self.calc.state.chain.map.len() {
            let map = std::mem::take(&mut self.calc.state.chain.map);
            let live: Vec<(i64, FormulaId)> = map
                .into_iter()
                .chain(pend)
                .filter(|&(k, g)| self.book().chain_holds(k, g))
                .collect();
            self.calc.state.chain.map = live.into_iter().collect();
        } else {
            for (k, g) in pend {
                if self.book().chain_holds(k, g) {
                    self.calc.state.chain.map.insert(k, g);
                }
            }
        }
    }

    fn front_merge(&mut self, from: usize) {
        if from == 0 {
            if let Some(f) = self
                .calc
                .state
                .creation
                .as_mut()
                .and_then(|s| s.fast.as_mut())
                .filter(|f| f.len > 0)
            {
                f.in_front = false;
            }
        }
        if self.calc.state.chain.front.len() <= from {
            return;
        }
        let c = &mut self.calc.state.chain;
        c.laid = None;
        let rest: Vec<(i64, FormulaId)> = c.front.drain(from..).collect();
        c.bound = rest[0].0;
        if rest.len() * 8 >= c.map.len() {
            let map = std::mem::take(&mut c.map);
            c.map = rest.into_iter().chain(map).collect();
        } else {
            for (k, g) in rest {
                c.map.insert(k, g);
            }
        }
    }

    fn front_push(&mut self, key: i64, fid: FormulaId) -> bool {
        if self.calc.options.no_fast_write {
            return false;
        }
        let c = &mut self.calc.state.chain;
        if c.front.is_empty() {
            let first = c.map.first_key_value().map(|e| *e.0);
            let pend = c.pend.first().map(|e| e.0);
            c.bound = first.into_iter().chain(pend).min().unwrap_or(i64::MAX);
        }
        if key >= c.bound {
            return false;
        }

        let block = self
            .calc
            .state
            .creation
            .as_ref()
            .and_then(|s| s.fast.as_ref())
            .filter(|f| f.len >= 1 && key == f.slot(f.len - 1))
            .map(|f| (f.len - 1, f.in_front));
        match block {
            Some((0, _)) => {
                if self
                    .calc
                    .state
                    .chain
                    .front
                    .front()
                    .is_some_and(|e| e.0 <= key)
                {
                    return false;
                }
                self.calc.state.chain.front.push_front((key, fid));
                if let Some(f) = self
                    .calc
                    .state
                    .creation
                    .as_mut()
                    .and_then(|s| s.fast.as_mut())
                {
                    f.in_front = true;
                }
            }
            Some((j, true)) => {
                self.front_merge(j);
                if self
                    .calc
                    .state
                    .chain
                    .front
                    .back()
                    .is_some_and(|e| e.0 >= key)
                {
                    return false;
                }
                self.calc.state.chain.front.push_back((key, fid));
            }
            _ => {
                let at_start = match (
                    self.calc.state.chain.front.front(),
                    self.calc.state.chain.front.back(),
                ) {
                    (None, _) => true,
                    (Some(a), _) if key < a.0 => true,
                    (_, Some(b)) if key > b.0 => false,
                    _ => return false,
                };
                if let Some(f) = self
                    .calc
                    .state
                    .creation
                    .as_mut()
                    .and_then(|s| s.fast.as_mut())
                    .filter(|f| f.len > 0)
                {
                    f.in_front = false;
                }
                if at_start {
                    self.calc.state.chain.front.push_front((key, fid));
                } else {
                    self.calc.state.chain.front.push_back((key, fid));
                }
            }
        }
        let c = &mut self.calc.state.chain;
        c.laid = None;
        c.max = c.max.max(key);
        true
    }

    fn front_renumber(&mut self, n: usize, keys: impl Fn(usize) -> i64) -> bool {
        let c = &self.calc.state.chain;
        if c.front.len() < n || n == 0 {
            return n == 0;
        }
        let top = keys(n - 1);
        let above = c.front.get(n).map_or(c.bound, |e| e.0.min(c.bound));
        if top >= above || !(0..n).all(|j| self.book().chain_holds(c.front[j].0, c.front[j].1)) {
            return false;
        }
        let mut moved = Vec::with_capacity(n);
        for j in 0..n {
            let key = keys(j);
            let g = {
                let e = &mut self.calc.state.chain.front[j];
                e.0 = key;
                e.1
            };
            self.calc.state.topo += 1;
            self.model.hot_mut(g).seq = key;
            moved.push((g, key));
        }
        self.calc.state.chain.laid = None;
        self.calc.state.walk.renumber_some(&moved);
        true
    }

    fn chain_map(&mut self) -> &mut BTreeMap<i64, FormulaId> {
        self.chain_flush();
        self.calc.state.chain.laid = None;
        &mut self.calc.state.chain.map
    }

    fn chain_put(&mut self, key: i64, fid: FormulaId) {
        self.chain_flush();
        let c = &mut self.calc.state.chain;
        c.laid = None;
        c.max = c.max.max(key);
        c.map.insert(key, fid);
    }

    pub fn chain_next(&mut self, key: i64) -> Option<i64> {
        loop {
            let (k, g) = {
                let (&k, &g) = self.chain_map().range(key + 1..).next()?;
                (k, g)
            };
            if self.book().chain_holds(k, g) {
                return Some(k);
            }
            self.calc.state.chain.map.remove(&k);
        }
    }

    pub fn chain_top(&mut self) -> i64 {
        if let Some(key) = self.fast_top() {
            return key;
        }
        let key = self.calc.state.next_new_seq;
        self.calc.state.next_new_seq -= GAP;
        if let Some(scope) = &mut self.calc.state.creation {
            scope.keys.push(key);
        }
        key
    }

    fn fast_top(&mut self) -> Option<i64> {
        let n0 = self.calc.state.next_new_seq;
        if self.calc.options.no_fast_creation {
            return None;
        }
        let scope = self.calc.state.creation.as_mut()?;
        if scope.legacy {
            return None;
        }
        let fresh = scope.fast.is_none();
        let f = scope.fast.get_or_insert(Fast {
            n0,
            cap: 1,
            len: 0,
            flushed: 0,
            in_front: true,
        });
        if fresh {
            self.calc.state.walk.perturbed = false;
        }
        if f.len == f.cap && f.in_front {
            let (len, n0, cap) = (f.len, f.n0, f.cap * 2);
            debug_assert!((0..len).all(|j| self
                .calc
                .state
                .chain
                .front
                .get(j)
                .is_some_and(|e| e.0 == n0 - (len - 1 - j) as i64 * GAP)));
            let slot = |j: usize| n0 - (cap - 1 - j) as i64 * GAP;
            if self.front_renumber(len, slot) {
                let f = self.calc.state.creation.as_mut()?.fast.as_mut()?;
                f.cap = cap;
            } else {
                self.chain_flush();
            }
        }
        let f = self.calc.state.creation.as_mut()?.fast.as_mut()?;
        if f.len == f.cap {
            let old: Vec<i64> = (0..f.len).map(|j| f.slot(j)).collect();
            f.cap *= 2;
            let new: Vec<i64> = (0..old.len()).map(|j| f.slot(j)).collect();
            let mut moved = Vec::new();
            for (&o, &n) in old.iter().zip(&new) {
                let held = self.chain_map().get(&o).copied();
                if let Some(g) = held.filter(|&g| self.book().chain_holds(o, g)) {
                    self.chain_map().remove(&o);
                    self.chain_put(n, g);
                    self.calc.state.topo += 1;
                    self.model.hot_mut(g).seq = n;
                    moved.push((g, n));
                }
            }
            self.calc.state.walk.renumber_some(&moved);
        }
        let f = self.calc.state.creation.as_mut()?.fast.as_mut()?;
        let key = f.slot(f.len);
        f.len += 1;
        let low = f.slot(0);
        self.calc.state.next_new_seq = low - GAP;
        Some(key)
    }

    fn fast_flush(&mut self) -> bool {
        let Some(f) = self
            .calc
            .state
            .creation
            .as_mut()
            .and_then(|s| s.fast.as_mut())
        else {
            return false;
        };
        let (len, flushed) = (f.len, f.flushed);
        f.flushed = len;

        let moved = len - flushed >= 2 || (len > flushed && flushed >= 1);
        if moved && (self.calc.state.walk.perturbed || !self.calc.state.walk.renamed.is_empty()) {
            let fids = self.fast_holders();
            self.calc.state.walk.rekey(&fids);
            self.calc.state.walk.perturbed = false;
        }
        true
    }

    fn fast_holders(&mut self) -> Vec<FormulaId> {
        let Some(f) = self
            .calc
            .state
            .creation
            .as_ref()
            .and_then(|s| s.fast.as_ref())
        else {
            return Vec::new();
        };
        let keys: Vec<i64> = (0..f.len).map(|j| f.slot(j)).collect();
        keys.into_iter()
            .filter_map(|k| {
                let held = self.chain_map().get(&k).copied();
                held.filter(|&g| self.book().chain_holds(k, g))
            })
            .collect()
    }

    pub fn fast_leaves(&mut self, fid: FormulaId) {
        let Some((lo, hi)) = self.fast_region() else {
            return;
        };
        let seq = self
            .model
            .hot
            .get(fid as usize)
            .filter(|h| h.live)
            .map(|h| h.seq);
        if seq.is_some_and(|k| lo <= k && k <= hi) {
            self.fast_to_legacy();
        }
    }

    fn fast_to_legacy(&mut self) {
        let Some(scope) = self.calc.state.creation.as_mut() else {
            return;
        };
        scope.legacy = true;
        let Some(f) = scope.fast.take() else {
            return;
        };
        let fids = self.fast_layout(&f, f.flushed);
        let pool: Vec<i64> = (0..f.len).map(|i| f.n0 - i as i64 * GAP).collect();
        let seen = f.flushed.min(fids.len());
        if let Some(scope) = self.calc.state.creation.as_mut() {
            scope.resolved = seen;
            scope.keys = pool;
            scope.order = fids[..seen].to_vec();
        }
    }

    fn fast_layout(&mut self, f: &Fast, flushed: usize) -> Vec<FormulaId> {
        if f.in_front && flushed == f.len {
            let (n0, len) = (f.n0, f.len);
            if self.front_renumber(len, |i| n0 - (len - 1 - i) as i64 * GAP) {
                self.calc.state.next_new_seq = f.n0 - f.len as i64 * GAP;
                return self
                    .calc
                    .state
                    .chain
                    .front
                    .iter()
                    .take(len)
                    .map(|e| e.1)
                    .collect();
            }
        }
        let keys: Vec<i64> = (0..f.len).map(|j| f.slot(j)).collect();
        let mut fids = Vec::with_capacity(f.len);
        for &k in &keys {
            let held = self.chain_map().get(&k).copied();
            if let Some(g) = held.filter(|&g| self.book().chain_holds(k, g)) {
                fids.push(g);
            }
        }
        for &k in &keys {
            self.chain_map().remove(&k);
        }
        let mut moved = Vec::with_capacity(fids.len());
        for (i, &g) in fids.iter().enumerate() {
            let key = if i < flushed {
                f.n0 - (flushed - 1 - i) as i64 * GAP
            } else {
                f.n0 - i as i64 * GAP
            };
            self.chain_put(key, g);
            self.calc.state.topo += 1;
            self.model.hot_mut(g).seq = key;
            moved.push((g, key));
        }
        self.calc.state.walk.renumber_some(&moved);
        self.calc.state.next_new_seq = f.n0 - f.len as i64 * GAP;
        fids
    }

    fn fast_finish(&mut self) {
        if let Some(f) = self
            .calc
            .state
            .creation
            .as_mut()
            .and_then(|s| s.fast.take())
        {
            self.fast_layout(&f, f.len);
        }
    }

    pub fn open_creation(&mut self) -> bool {
        if self.calc.state.creation.is_some() || self.calc.passes.notifying {
            return false;
        }
        self.calc.state.creation = Some(Creation::default());
        true
    }

    pub fn close_creation(&mut self) {
        self.flush_creation();
        self.fast_finish();
        self.calc.state.creation = None;
    }

    pub fn flush_creation(&mut self) {
        if !self.fast_flush() {
            self.order_creation();
        }
    }

    fn order_creation(&mut self) {
        let Some(mut scope) = self.calc.state.creation.take() else {
            return;
        };

        for &k in &scope.keys[scope.resolved..] {
            let held = self.chain_map().get(&k).copied();
            if let Some(g) = held {
                if self.book().chain_holds(k, g) {
                    scope.order.retain(|&o| o != g);
                    scope.order.push(g);
                }
            }
        }
        scope.resolved = scope.keys.len();
        let pool: rustc_hash::FxHashSet<i64> = scope.keys.iter().copied().collect();
        let fids: Vec<FormulaId> = scope
            .order
            .iter()
            .copied()
            .filter(|&g| {
                self.model.hot.get(g as usize).is_some_and(|h| {
                    h.live && pool.contains(&h.seq) && self.book().chain_holds(h.seq, g)
                })
            })
            .collect();
        scope.order.clone_from(&fids);
        self.calc.state.creation = Some(scope);
        if fids.len() < 2 {
            return;
        }
        let mut keys: Vec<i64> = fids.iter().map(|&g| self.model.hot(g).seq).collect();
        keys.sort_unstable();
        let mut moved = false;
        for (&k, &g) in keys.iter().zip(&fids) {
            if self.model.hot(g).seq != k {
                self.chain_put(k, g);
                self.calc.state.topo += 1;
                self.model.hot_mut(g).seq = k;
                moved = true;
            }
        }
        if moved {
            self.calc.state.walk.rekey(&fids);
        }
    }

    pub fn chain_set_seq(&mut self, fid: FormulaId, seq: i64) {
        self.fast_to_legacy();
        let cur = self.model.hot(fid).seq;
        if cur == seq {
            return;
        }
        self.chain_map().remove(&cur);
        self.chain_put(seq, fid);
        self.calc.state.topo += 1;
        self.model.hot_mut(fid).seq = seq;
        self.calc.state.chain_epoch += 1;
    }

    pub fn chain_to_top(&mut self, fid: FormulaId) {
        self.fast_leaves(fid);
        let old = self.model.hot(fid).seq;
        self.chain_map().remove(&old);
        let key = self.chain_top();
        self.calc.state.topo += 1;
        self.model.hot_mut(fid).seq = key;
        self.chain_put(key, fid);
    }

    pub fn chain_insert(&mut self, fid: FormulaId) {
        let key = self.model.hot(fid).seq;
        if self.front_push(key, fid) {
            return;
        }
        self.chain_put(key, fid);
    }

    pub fn chain_before(&mut self, prec: FormulaId, fid: FormulaId) {
        self.fast_to_legacy();
        if fid == prec || !self.model.live_formula(prec) {
            return;
        }
        let own = self.model.hot(fid).seq;
        let old = self.model.hot(prec).seq;
        if old < own {
            return;
        }
        let prev = loop {
            match self
                .chain_map()
                .range(..own)
                .next_back()
                .map(|(&k, &g)| (k, g))
            {
                None => break None,
                Some((k, g)) if self.book().chain_holds(k, g) => break Some(k),
                Some((k, _)) => {
                    self.calc.state.chain.map.remove(&k);
                }
            }
        };
        let key = match prev {
            Some(p) if own - p >= 2 => p + (own - p) / 2,
            Some(p) => {
                self.chain_spread(p);
                let o = self.model.hot(fid).seq;
                p + (o - p) / 2
            }
            None => own - GAP,
        };
        self.chain_map().remove(&old);
        self.calc.state.topo += 1;
        self.model.hot_mut(prec).seq = key;
        self.chain_put(key, prec);
        if key <= self.calc.state.next_new_seq {
            self.calc.state.next_new_seq = key - GAP;
        }
    }

    pub fn chain_after(&mut self, fid: FormulaId, prec: FormulaId) {
        self.fast_to_legacy();
        if fid == prec || !self.model.live_formula(prec) {
            return;
        }
        let p = self.model.hot(prec).seq;
        if p == self.calc.state.chain.max {
            let key = p + GAP;
            self.calc.state.chain.pend.push((key, fid));
            self.calc.state.chain.laid = None;
            self.calc.state.chain.max = key;
            self.calc.state.chain.bound = self.calc.state.chain.bound.min(key);
            self.calc.state.topo += 1;
            self.model.hot_mut(fid).seq = key;
            return;
        }
        let own = self.model.hot(fid).seq;
        let next = self.chain_next(p);
        if next == Some(own) {
            return;
        }
        let key = match next {
            None => p + GAP,
            Some(n) if n - p >= 2 => p + (n - p) / 2,
            Some(_) => {
                self.chain_spread(p);
                let n = self.chain_next(p).unwrap_or(p + 2 * GAP);
                p + (n - p) / 2
            }
        };
        self.chain_map().remove(&own);
        self.calc.state.topo += 1;
        self.model.hot_mut(fid).seq = key;
        self.chain_put(key, fid);
    }

    fn chain_spread(&mut self, p: i64) {
        self.chain_flush();
        let mut n = 2usize;
        loop {
            let mut run: Vec<(i64, FormulaId)> = Vec::with_capacity(n);
            let mut stale = Vec::new();
            for (&k, &g) in self.calc.state.chain.map.range(p..) {
                if run.len() == n {
                    break;
                }
                if self.book().chain_holds(k, g) {
                    run.push((k, g));
                } else {
                    stale.push(k);
                }
            }
            for k in stale {
                self.calc.state.chain.map.remove(&k);
            }
            let last = run.last().map_or(p, |r| r.0);
            let end = match self.chain_next(last) {
                Some(e) => e,
                None => last + GAP * (run.len() as i64 + 1),
            };
            let len = run.len() as i64 + 1;
            if run.len() < n || end - p > len * len * 4 {
                let step = ((end - p) / len).max(1);
                for (k, _) in &run {
                    self.calc.state.chain.map.remove(k);
                }
                for (i, &(_, g)) in run.iter().enumerate() {
                    let key = p + i as i64 * step;
                    self.calc.state.topo += 1;
                    self.model.hot_mut(g).seq = key;
                    self.chain_put(key, g);
                }
                return;
            }
            n *= 2;
        }
    }

    pub fn chain_reset(&mut self, ids: &[FormulaId]) {
        self.fast_to_legacy();
        self.calc.state.chain_epoch += 1;
        let fast = !self.calc.options.no_chain_fast;
        if fast
            && (self.book().chain_laid().is_some_and(|l| l == ids)
                || self.book().chain_is_laid_out(ids))
        {
            self.calc.stats.chain_kept += 1;
            let frees = self.calc.state.frees;
            if self.calc.state.chain.laid.is_none() {
                self.calc.state.chain.laid = Some((ids.to_vec(), frees));
            }
            return;
        }
        for (rank, &fid) in ids.iter().enumerate() {
            self.calc.state.topo += 1;
            self.model.hot_mut(fid).seq = (rank as i64 + 1) * GAP;
        }

        self.calc.state.chain = ChainMap {
            front: Default::default(),
            bound: i64::MAX,
            map: ids
                .iter()
                .enumerate()
                .map(|(rank, &fid)| ((rank as i64 + 1) * GAP, fid))
                .collect::<BTreeMap<_, _>>(),
            pend: Vec::new(),
            max: ids.len() as i64 * GAP,
            laid: Some((ids.to_vec(), self.calc.state.frees)),
        };
        self.calc.state.next_new_seq = -GAP;
    }

    pub fn chain_reenter(&mut self, ids: &[FormulaId]) {
        for &fid in ids {
            let old = self.model.hot(fid).seq;
            self.chain_map().remove(&old);
            let key = self.chain_top();
            self.calc.state.topo += 1;
            self.model.hot_mut(fid).seq = key;
            self.chain_put(key, fid);
            self.calc.state.walk.raise(fid);
        }
    }
}
