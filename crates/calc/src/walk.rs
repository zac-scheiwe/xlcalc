use std::cmp::Reverse;
use std::collections::{BTreeMap, BinaryHeap};
use std::sync::Arc;

use rustc_hash::{FxHashMap, FxHashSet};

use crate::eval::{eval_formula, EvalCtx, Interrupt};
use crate::host::BookMut;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_core::{Array, Value, XlError};
use xlcalc_fnlib::types::{Area, Operand};
use xlcalc_model::workbook::precs::Prec;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, Entry, FormulaId};

pub const HEAD: u32 = u32::MAX;

const MAX_PASSES: usize = 256;

const RECORD_AT: u8 = 4;

const ABORTS_MAX: u8 = 5;

const RECORD_MAX: u32 = 50;

#[derive(Default)]
pub struct Recorded {
    areas: Vec<Area>,
    refs: u32,
}

impl Recorded {
    pub fn add(&mut self, areas: &[Area]) {
        if self.refs < RECORD_MAX {
            self.refs += 1;
            self.areas.extend_from_slice(areas);
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
pub struct Node {
    pub fid: FormulaId,
    pub m: u32,
}

impl Node {
    pub fn head(fid: FormulaId) -> Node {
        Node { fid, m: HEAD }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum St {
    Clean,

    Edited,

    Left,

    Failed,

    Pending,

    Deferred,

    Stored,
}

fn pullable(s: St) -> bool {
    matches!(s, St::Edited | St::Left | St::Stored)
}

#[derive(Default)]
pub struct States {
    heads: Vec<St>,
    members: FxHashMap<Node, St>,

    nonclean: usize,

    log: std::sync::Mutex<(Vec<FormulaId>, bool)>,

    watch: std::sync::atomic::AtomicBool,

    gen: u64,

    prefixes: std::sync::Mutex<FxHashMap<(SheetId, u32, u32), Prefix>>,

    fresh: Vec<Node>,
}

#[derive(Clone, Copy)]
struct Prefix {
    pos: u32,
    gen: u64,
    stamp: u64,
}

const LOG_LIMIT: usize = 1 << 20;

pub fn drain_unclean(wb: crate::host::BookRef<'_>) {
    if !wb
        .calc
        .state
        .walk
        .st
        .watch
        .swap(true, std::sync::atomic::Ordering::Relaxed)
    {
        return;
    }
    let Ok(mut log) = wb.calc.state.walk.st.log.lock() else {
        return;
    };
    if log.0.is_empty() && !log.1 {
        return;
    }
    if std::mem::take(&mut log.1) {
        for sh in wb.model.sheets.iter() {
            sh.cells.note_unclean_all();
        }
    }
    for fid in log.0.drain(..) {
        if let Some(Some(f)) = wb.model.formulas.get(fid as usize) {
            if let Some(sh) = wb.model.sheet(f.addr.sheet) {
                sh.cells.note_unclean(f.addr.col);
            }
        }
    }
}

impl States {
    pub fn get(&self, n: Node) -> St {
        if n.m == HEAD {
            self.heads.get(n.fid as usize).copied().unwrap_or(St::Clean)
        } else {
            self.members.get(&n).copied().unwrap_or(St::Clean)
        }
    }

    pub fn set(&mut self, n: Node, s: St) {
        let old = if n.m == HEAD {
            let i = n.fid as usize;
            if i >= self.heads.len() {
                if s == St::Clean {
                    return;
                }
                self.heads.resize(i + 1, St::Clean);
            }
            std::mem::replace(&mut self.heads[i], s)
        } else if s == St::Clean {
            self.members.remove(&n).unwrap_or(St::Clean)
        } else {
            self.members.insert(n, s).unwrap_or(St::Clean)
        };
        if s != St::Clean && *self.watch.get_mut() {
            if let Ok(log) = self.log.get_mut() {
                if log.0.len() >= LOG_LIMIT {
                    log.0.clear();
                    log.1 = true;
                }
                log.0.push(n.fid);
            }
        }
        match (old == St::Clean, s == St::Clean) {
            (true, false) => {
                self.nonclean += 1;
                self.gen += 1;
                self.fresh.push(n);
            }
            (false, true) => self.nonclean -= 1,
            _ => {}
        }
    }

    fn candidates(&mut self) -> Vec<Node> {
        self.fresh.sort_unstable();
        self.fresh.dedup();
        self.fresh.clone()
    }

    fn prune(&mut self) {
        let mut fresh = std::mem::take(&mut self.fresh);
        fresh.retain(|&n| self.get(n) != St::Clean);
        self.fresh = fresh;
    }

    pub fn any_nonclean(&self) -> bool {
        self.nonclean > 0
    }

    fn nodes(&self) -> Vec<Node> {
        let heads = self
            .heads
            .iter()
            .enumerate()
            .filter(|(_, &s)| s != St::Clean)
            .map(|(i, _)| Node::head(i as FormulaId));
        heads.chain(self.members.keys().copied()).collect()
    }

    fn retain_formulas(&mut self, keep: impl Fn(FormulaId) -> bool) {
        let mut gone = 0;
        for (i, s) in self.heads.iter_mut().enumerate() {
            if *s != St::Clean && !keep(i as FormulaId) {
                *s = St::Clean;
                gone += 1;
            }
        }
        let before = self.members.len();
        self.members.retain(|n, _| keep(n.fid));
        gone += before - self.members.len();
        self.nonclean -= gone;
    }
}

#[derive(Default)]
struct Idents(Vec<Option<Ident>>);

impl Idents {
    fn get(&self, g: FormulaId) -> Option<&Ident> {
        self.0.get(g as usize).and_then(|i| i.as_ref())
    }

    fn contains(&self, g: FormulaId) -> bool {
        self.get(g).is_some()
    }

    fn insert(&mut self, g: FormulaId, id: Ident) {
        let i = g as usize;
        if i >= self.0.len() {
            self.0.resize(i + 1, None);
        }
        self.0[i] = Some(id);
    }

    fn remove(&mut self, g: FormulaId) {
        if let Some(slot) = self.0.get_mut(g as usize) {
            *slot = None;
        }
    }
}

#[derive(Default)]
pub struct WalkState {
    valid: bool,
    epoch: u64,
    chain: Vec<Node>,
    st: States,

    ident: Idents,

    pub running: bool,

    pub dirtied: Vec<FormulaId>,

    pub ran_dirty: Vec<FormulaId>,

    topo_seen: u64,

    slots: Slots,

    pub renamed: Vec<(FormulaId, FormulaId)>,

    spill_nodes: Vec<Node>,

    lifted: FxHashMap<FormulaId, Vec<(Node, St)>>,

    pub perturbed: bool,

    aborts: FxHashMap<Node, u8>,

    recorded: Option<Vec<Area>>,
}

type Ident = (i64, i64, Option<(u32, u32)>);

impl WalkState {
    pub fn state(&self, n: Node) -> St {
        self.st.get(n)
    }

    fn set(&mut self, n: Node, s: St) {
        self.st.set(n, s);
    }

    fn bump(&mut self, n: Node) {
        let c = self.aborts.entry(n).or_insert(0);
        if *c < ABORTS_MAX {
            *c += 1;
        }
    }

    fn start_recording(&mut self, n: Node) -> bool {
        if self.aborts.get(&n).is_some_and(|&c| c >= RECORD_AT) {
            self.aborts.remove(&n);
            true
        } else {
            false
        }
    }

    pub fn tracking(&self) -> bool {
        self.valid && !self.running
    }

    pub fn in_use(&self) -> bool {
        self.valid
    }

    pub fn renumber(&mut self, keys: &FxHashMap<FormulaId, i64>, epoch: u64) {
        for (f, id) in self.ident.0.iter_mut().enumerate() {
            if let (Some(id), Some(&k)) = (id.as_mut(), keys.get(&(f as FormulaId))) {
                id.0 = k;
            }
        }
        self.epoch = epoch;
    }

    pub fn rekey(&mut self, fids: &[FormulaId]) {
        if !self.valid {
            return;
        }
        let set: FxHashSet<FormulaId> = fids.iter().copied().collect();
        let (mine, rest): (Vec<Node>, Vec<Node>) =
            self.chain.iter().partition(|n| set.contains(&n.fid));
        self.chain = rest;
        self.slots = Slots::default();
        for n in mine {
            let s = self.state(n);
            self.lifted.entry(n.fid).or_default().push((n, s));
            self.ident.remove(n.fid);
        }
    }

    pub fn renumber_some(&mut self, keys: &[(FormulaId, i64)]) {
        for &(f, k) in keys {
            if let Some(Some(id)) = self.ident.0.get_mut(f as usize) {
                id.0 = k;
            }
        }
    }

    pub fn raise(&mut self, fid: FormulaId) {
        if !self.valid {
            return;
        }
        self.perturbed = true;
        let (mine, rest): (Vec<Node>, Vec<Node>) = self.chain.iter().partition(|n| n.fid == fid);
        self.chain = mine.into_iter().chain(rest).collect();
        self.slots = Slots::default();
    }

    fn remark(&mut self, legacy: bool, check: bool, from: impl Fn(St) -> bool, to: St) {
        let nodes = if legacy {
            self.chain.clone()
        } else {
            self.st.candidates()
        };
        if check && !legacy {
            for &n in &self.chain {
                assert!(
                    !from(self.state(n)) || nodes.binary_search(&n).is_ok(),
                    "walk: remark would miss a node"
                );
            }
        }
        for n in nodes {
            if from(self.state(n)) {
                self.set(n, to);
            }
        }
    }

    pub fn settle(&mut self, calculated: impl Fn(FormulaId) -> bool) {
        self.dirtied.retain(|&f| !calculated(f));
        if !self.valid {
            return;
        }
        for n in self.st.nodes() {
            if calculated(n.fid) {
                self.set(n, St::Clean);
            }
        }
    }

    pub fn invalidate(&mut self) {
        if self.valid {
            *self = WalkState::default();
        }
    }
}

pub fn first_not_clean(
    wb: crate::host::BookRef<'_>,
    sheet: SheetId,
    col: u32,
    r0: u32,
    r1: u32,
    own: Option<FormulaId>,
) -> Option<u32> {
    let sh = wb.model.sheet(sheet)?;
    let st = &wb.calc.state.walk.st;
    let (gen, stamp) = (st.gen, sh.cells.column_stamp(col));
    let key = (sheet, col, r0);
    let mut start = r0;
    if let Ok(map) = st.prefixes.lock() {
        if let Some(p) = map.get(&key) {
            if p.gen == gen && p.stamp == stamp {
                start = p.pos.max(r0);
            }
        }
    }
    if start > r1 {
        return None;
    }
    let mut found = None;
    sh.cells
        .for_each_in_until(Rect::new(start, col, r1, col), |r, _, e| {
            if let Entry::Formula(fid) = e {
                if crate::functions::criteria::ifs::plain_formula(wb, own, true, *fid).is_none() {
                    found = Some(r);
                    return false;
                }
            }
            true
        });
    if let Ok(mut map) = st.prefixes.lock() {
        if map.len() >= 64 {
            map.clear();
        }
        let pos = found.unwrap_or(r1.saturating_add(1));
        map.insert(key, Prefix { pos, gen, stamp });
    }
    found
}

pub fn active(wb: crate::host::BookRef<'_>) -> bool {
    !wb.model.settings.multi_threaded
        && (wb.model.settings.mode == CalcMode::Automatic || wb.calc.state.manual_walk)
}

pub fn chain_positions(
    wb: crate::host::BookRef<'_>,
    fids: &[FormulaId],
) -> Option<Vec<Option<usize>>> {
    let w = &wb.calc.state.walk;
    if !w.valid || w.epoch != wb.calc.state.chain_epoch {
        return None;
    }
    let want: FxHashMap<FormulaId, usize> = fids.iter().enumerate().map(|(i, &g)| (g, i)).collect();
    let mut out = vec![None; fids.len()];
    let mut left = want.len();
    for (pos, n) in w.chain.iter().enumerate() {
        if left == 0 {
            break;
        }
        if let Some(&i) = want.get(&n.fid) {
            if out[i].is_none() {
                out[i] = Some(pos);
                left -= 1;
            }
        }
    }
    for (i, &g) in fids.iter().enumerate() {
        if !live(wb, g) || w.ident.get(g) != Some(&ident(wb, g)) {
            out[i] = None;
        }
    }
    Some(out)
}

pub fn chain_fids(wb: crate::host::BookRef<'_>) -> Option<Vec<FormulaId>> {
    let w = &wb.calc.state.walk;
    if !w.valid || w.epoch != wb.calc.state.chain_epoch {
        return None;
    }
    let mut seen = rustc_hash::FxHashSet::default();
    let mut walked = Vec::new();
    for n in &w.chain {
        let g = n.fid;
        if live(wb, g) && w.ident.get(g) == Some(&ident(wb, g)) && seen.insert(g) {
            walked.push(g);
        }
    }
    let mut new: Vec<FormulaId> = wb
        .model
        .formula_ids()
        .filter(|g| !seen.contains(g))
        .collect();
    new.sort_by_key(|&g| wb.model.hot(g).seq);
    new.extend(walked);
    Some(new)
}

fn legacy(wb: crate::host::BookRef<'_>) -> bool {
    wb.calc.options.legacy_sched
}

fn live(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    wb.model
        .formulas
        .get(fid as usize)
        .is_some_and(|f| f.is_some())
}

fn members(wb: crate::host::BookRef<'_>, fid: FormulaId) -> Option<(u32, u32)> {
    wb.model.formula(fid).array.filter(|&(r, c)| r * c > 1)
}

fn nodes_of(wb: crate::host::BookRef<'_>, fid: FormulaId) -> Vec<Node> {
    let mut v = Vec::new();
    if let Some((r, c)) = members(wb, fid) {
        v.extend((0..r * c).map(|m| Node { fid, m }));
    } else {
        v.push(Node::head(fid));
    }
    v
}

pub fn node_at(wb: crate::host::BookRef<'_>, fid: FormulaId, row: u32, col: u32) -> Node {
    let f = wb.model.formula(fid);
    match f.array {
        Some((r, c))
            if r * c > 1
                && row >= f.addr.row
                && col >= f.addr.col
                && row - f.addr.row < r
                && col - f.addr.col < c =>
        {
            Node {
                fid,
                m: (row - f.addr.row) * c + (col - f.addr.col),
            }
        }
        _ => Node::head(fid),
    }
}

pub fn read_target(wb: crate::host::BookRef<'_>, n: Node) -> Option<(Node, bool)> {
    let w = &wb.calc.state.walk;
    match w.state(n) {
        St::Clean => None,
        St::Deferred => {
            let h = Node::head(n.fid);
            Some((h, pullable(w.state(h))))
        }
        s => Some((n, pullable(s))),
    }
}

pub fn first_in_areas(
    wb: crate::host::BookRef<'_>,
    caller: Option<FormulaId>,
    areas: &[xlcalc_fnlib::types::Area],
) -> Option<Node> {
    let w = &wb.calc.state.walk;
    let mut best: Option<((usize, u32, u32), Node)> = None;
    for &n in &w.chain {
        if Some(n.fid) == caller || !live(wb, n.fid) || !pullable(w.state(n)) {
            continue;
        }
        let (sheet, rect) = node_area(wb, n);
        for (i, a) in areas.iter().enumerate() {
            if a.sheet == sheet && a.rect.intersects(&rect) {
                let key = (i, rect.r0, rect.c0);
                if best.is_none_or(|(k, _)| key > k) {
                    best = Some((key, n));
                }
            }
        }
    }
    best.map(|(_, n)| n)
}

fn node_area(wb: crate::host::BookRef<'_>, n: Node) -> (SheetId, Rect) {
    let f = wb.model.formula(n.fid);
    match (n.m, f.array) {
        (HEAD, _) => formula_area(wb, n.fid),
        (m, Some((_, c))) => (
            f.addr.sheet,
            Rect::cell(f.addr.row + m / c, f.addr.col + m % c),
        ),
        (_, None) => formula_area(wb, n.fid),
    }
}

pub fn partly_clean(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    let w = &wb.calc.state.walk;
    w.ident.contains(fid)
        && members(wb, fid).is_some()
        && w.state(Node::head(fid)) == St::Clean
        && nodes_of(wb, fid)
            .into_iter()
            .any(|n| matches!(w.state(n), St::Clean | St::Stored))
}

fn ident(wb: crate::host::BookRef<'_>, fid: FormulaId) -> Ident {
    let f = wb.model.formula(fid);
    (wb.model.hot(fid).seq, wb.model.cold(fid).born, f.array)
}

fn initial(wb: crate::host::BookRef<'_>, fid: FormulaId) -> Vec<(Node, St)> {
    let f = wb.model.formula(fid);
    let dirty = wb.model.hot(fid).dirty;
    let edited = |d: bool| if d { St::Edited } else { St::Clean };
    match members(wb, fid) {
        None => vec![(Node::head(fid), edited(dirty))],
        Some((r, c)) => {
            let fresh = dirty && f.stored == 0;
            let mut v = vec![(Node::head(fid), edited(fresh))];
            for m in 0..r * c {
                let s = if fresh { St::Deferred } else { edited(dirty) };
                v.push((Node { fid, m }, s));
            }
            v
        }
    }
}

fn apply_dirty(wb: &mut BookMut<'_>, fid: FormulaId) {
    let nodes = nodes_of(wb.book(), fid);
    let block = members(wb.book(), fid).is_some();
    let w = &mut wb.calc.state.walk;
    if block && w.state(Node::head(fid)) != St::Clean {
        w.set(Node::head(fid), St::Edited);
        return;
    }
    for n in nodes {
        if matches!(w.state(n), St::Clean | St::Stored) {
            w.set(n, St::Edited);
        }
    }
}

fn sync(wb: &mut BookMut<'_>) {
    let epoch = wb.calc.state.chain_epoch;
    let rebuild = !wb.calc.state.walk.valid || wb.calc.state.walk.epoch != epoch;

    let still = !rebuild
        && !legacy(wb.book())
        && wb.calc.state.walk.topo_seen == wb.calc.state.topo
        && wb.calc.state.walk.renamed.is_empty()
        && wb.calc.state.walk.lifted.is_empty();
    if still {
        if wb.calc.options.walk_check {
            check_still(wb.book());
        }
    } else {
        wb.calc.state.walk.slots = Slots::default();
        sync_chain(wb, rebuild);
    }
    sync_states(wb, rebuild);
    let w = &mut wb.calc.state.walk;
    w.epoch = epoch;
    w.topo_seen = wb.calc.state.topo;
    w.valid = true;
}

fn sync_chain(wb: &mut BookMut<'_>, rebuild: bool) {
    if rebuild {
        wb.calc.state.walk = WalkState::default();
    } else {
        for (old, new) in std::mem::take(&mut wb.calc.state.walk.renamed) {
            if !live(wb.book(), new) || members(wb.book(), new).is_some() {
                continue;
            }
            let id = ident(wb.book(), new);
            let w = &mut wb.calc.state.walk;
            if let Some(pos) = w.chain.iter().position(|n| n.fid == old) {
                w.chain[pos] = Node::head(new);
                w.st.set(Node::head(old), St::Clean);
                w.st.set(Node::head(new), St::Edited);
                w.ident.remove(old);
                w.ident.insert(new, id);
            }
        }

        let mut ok = vec![false; wb.calc.state.walk.ident.0.len()];
        for (g, id) in wb.calc.state.walk.ident.0.iter().enumerate() {
            if let Some(id) = id {
                ok[g] = live(wb.book(), g as FormulaId) && ident(wb.book(), g as FormulaId) == *id;
            }
        }
        let w = &mut wb.calc.state.walk;
        let keep = |g: FormulaId| ok.get(g as usize).copied().unwrap_or(false);
        w.chain.retain(|n| keep(n.fid));
        w.st.retain_formulas(keep);
        for (g, id) in w.ident.0.iter_mut().enumerate() {
            if !keep(g as FormulaId) {
                *id = None;
            }
        }
    }

    let order: Vec<FormulaId> = wb
        .calc
        .state
        .chain
        .iter()
        .filter(|&(&k, &g)| {
            wb.model
                .hot
                .get(g as usize)
                .is_some_and(|h| h.live && h.seq == k)
                && !wb.calc.state.walk.ident.contains(g)
        })
        .map(|(_, &g)| g)
        .collect();
    let mut front = Vec::new();
    let mut lifted = std::mem::take(&mut wb.calc.state.walk.lifted);

    let mut block = Vec::new();
    let region = wb.fast_region().filter(|_| !rebuild);
    let order: Vec<FormulaId> = match region {
        Some((lo, hi)) => {
            let (b, o): (Vec<_>, Vec<_>) = order.into_iter().partition(|&g| {
                let k = wb.model.hot(g).seq;
                lo <= k && k <= hi
            });
            block = b;
            o
        }
        None => order,
    };
    let mut block_nodes = Vec::new();
    for g in block {
        let id = ident(wb.book(), g);
        let nodes = lifted.remove(&g).unwrap_or_else(|| initial(wb.book(), g));
        for (n, s) in nodes {
            block_nodes.push(n);
            wb.calc.state.walk.set(n, s);
        }
        wb.calc.state.walk.ident.insert(g, id);
    }
    for g in order {
        if wb.calc.state.walk.ident.contains(g) {
            continue;
        }
        let id = ident(wb.book(), g);
        let nodes = lifted.remove(&g).unwrap_or_else(|| initial(wb.book(), g));
        for (n, s) in nodes {
            front.push(n);
            wb.calc.state.walk.set(n, s);
        }
        wb.calc.state.walk.ident.insert(g, id);
    }
    let mut rest = std::mem::take(&mut wb.calc.state.walk.chain);
    if let Some((lo, hi)) = region {
        let held = rest.partition_point(|n| {
            let k = wb.model.hot(n.fid).seq;
            lo <= k && k <= hi
        });
        let tail = rest.split_off(held);
        rest.extend(block_nodes);
        rest.extend(front);
        rest.extend(tail);
        wb.calc.state.walk.chain = rest;
    } else {
        front.extend(rest);
        wb.calc.state.walk.chain = front;
    }
}

fn sync_states(wb: &mut BookMut<'_>, rebuild: bool) {
    let legacy = legacy(wb.book());

    let mut dirtied = std::mem::take(&mut wb.calc.state.walk.dirtied);
    if rebuild || legacy || wb.calc.options.walk_check {
        let had = dirtied.len();
        for g in 0..wb.calc.state.walk.ident.0.len() as FormulaId {
            if wb.calc.state.walk.ident.contains(g)
                && wb.model.hot(g).dirty
                && all_clean(wb.book(), g)
            {
                if !rebuild && !legacy {
                    assert!(
                        dirtied[..had].contains(&g),
                        "walk: a dirty formula was not recorded"
                    );
                }
                dirtied.push(g);
            }
        }
    }
    for g in dirtied {
        if live(wb.book(), g) && wb.calc.state.walk.ident.get(g) == Some(&ident(wb.book(), g)) {
            apply_dirty(wb, g);
        }
    }

    for g in std::mem::take(&mut wb.calc.state.whole_blocks) {
        if !(live(wb.book(), g) && members(wb.book(), g).is_some() && wb.model.hot(g).dirty) {
            continue;
        }
        for n in nodes_of(wb.book(), g) {
            wb.calc.state.walk.set(n, St::Deferred);
        }
        wb.calc.state.walk.set(Node::head(g), St::Edited);
    }

    let check = wb.calc.options.walk_check;
    let w = &mut wb.calc.state.walk;
    w.remark(
        legacy,
        check,
        |s| matches!(s, St::Left | St::Failed),
        St::Edited,
    );
}

fn check_still(wb: crate::host::BookRef<'_>) {
    let w = &wb.calc.state.walk;
    for (g, id) in w.ident.0.iter().enumerate() {
        if let Some(id) = id {
            let g = g as FormulaId;
            assert!(
                live(wb, g) && ident(wb, g) == *id,
                "walk: a formula changed without a topology change"
            );
        }
    }
    let new: Vec<_> = wb
        .calc
        .state
        .chain
        .iter()
        .filter(|&(&k, &g)| {
            wb.model
                .hot
                .get(g as usize)
                .is_some_and(|h| h.live && h.seq == k)
                && !w.ident.contains(g)
        })
        .map(|(&k, &g)| (k, g, wb.model.formula(g).addr))
        .collect();
    assert!(new.is_empty(), "walk: a new formula without a topology change {new:?} topo {} idents {} chain {} born {:?} seen {:?}", wb.calc.state.topo, w.ident.0.len(), w.chain.len(), new.first().map(|x| wb.model.cold(x.1).born), w.chain.iter().filter(|n| n.fid == new[0].1).count());
}

fn all_clean(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    let w = &wb.calc.state.walk;
    w.state(Node::head(fid)) == St::Clean
        && members(wb, fid)
            .is_none_or(|(r, c)| (0..r * c).all(|m| w.state(Node { fid, m }) == St::Clean))
}

fn any_uncalc(wb: crate::host::BookRef<'_>) -> bool {
    let w = &wb.calc.state.walk;
    let counted = w.st.any_nonclean();
    if wb.calc.options.walk_check {
        let scanned = w.chain.iter().any(|&n| w.state(n) != St::Clean);
        assert_eq!(counted, scanned, "walk: non-clean count out of step");
    }
    counted
}

pub fn recalc(wb: &mut BookMut<'_>, report: &mut RecalcReport) {
    sync(wb);
    if wb.calc.options.walk_trace {
        eprintln!("=== recalc {}", wb.calc.state.pass);
    }
    wb.calc.state.walk.running = true;
    if any_uncalc(wb.book()) {
        let mut passes = 0;
        let mut saved = None;
        while round(wb, 0, report, &mut passes, &mut saved) && passes < MAX_PASSES {
            let check = wb.calc.options.walk_check;
            wb.calc.state.walk.remark(
                legacy(wb.book()),
                check,
                |s| matches!(s, St::Edited | St::Left | St::Failed),
                St::Left,
            );
        }

        if any_uncalc(wb.book()) && passes < MAX_PASSES && !wb.model.settings.iteration {
            let p = saved.unwrap_or(0);
            round(wb, p, report, &mut passes, &mut saved);
        }
    }
    finish(wb);
    if let Ok(mut m) = wb.calc.state.window_memo.lock() {
        m.clear();
    }
    wb.calc.state.walk.running = false;
}

fn round(
    wb: &mut BookMut<'_>,
    mut pos: usize,
    report: &mut RecalcReport,
    passes: &mut usize,
    saved: &mut Option<usize>,
) -> bool {
    let mut circular = false;
    loop {
        let p = pass(wb, pos, report);
        *passes += 1;
        circular |= p.circular;
        *saved = p.valid.then_some(p.next);
        if !(p.progress && p.valid && *passes < MAX_PASSES) {
            return circular;
        }
        pos = p.next;
    }
}

struct PassEnd {
    next: usize,
    valid: bool,
    progress: bool,
    circular: bool,
}

struct Pass {
    removed: FxHashSet<usize>,
    reins: BTreeMap<usize, Vec<Node>>,
    u: Vec<(Node, St)>,
    in_u: FxHashSet<Node>,
    slot: Slots,
    progress: bool,
    circular: bool,
}

#[derive(Default)]
struct Slots {
    built: bool,
    head: Vec<u32>,
    member: FxHashMap<Node, usize>,
}

impl Slots {
    fn get(&mut self, chain: &[Node], n: Node) -> Option<usize> {
        if !self.built {
            self.built = true;
            let top = chain.iter().map(|n| n.fid as usize + 1).max().unwrap_or(0);
            self.head = vec![u32::MAX; top];
            for (i, &c) in chain.iter().enumerate() {
                if c.m == HEAD {
                    self.head[c.fid as usize] = i as u32;
                } else {
                    self.member.insert(c, i);
                }
            }
        }
        if n.m == HEAD {
            self.head
                .get(n.fid as usize)
                .filter(|&&k| k != u32::MAX)
                .map(|&k| k as usize)
        } else {
            self.member.get(&n).copied()
        }
    }
}

impl Pass {
    fn move_to_u(&mut self, chain: &[Node], n: Node, s: St) {
        self.u.push((n, s));
        self.in_u.insert(n);
        if let Some(k) = self.slot.get(chain, n) {
            self.removed.insert(k);
        }
    }

    fn reinsert(&mut self, chain: &[Node], root_slot: usize, n: Node) {
        self.reins.entry(root_slot).or_default().push(n);
        if let Some(k) = self.slot.get(chain, n) {
            self.removed.insert(k);
        }
    }

    fn unwind(&mut self, stack: &mut Vec<(Node, St)>, wb: &mut BookMut<'_>) {
        while let Some((n, s)) = stack.pop() {
            let keep = if s == St::Failed { St::Left } else { s };
            self.move_to_u(&wb.calc.state.walk.chain, n, keep);
            wb.calc.state.walk.set(n, St::Failed);
        }
    }
}

fn label(wb: crate::host::BookRef<'_>, n: Node) -> String {
    let f = wb.model.formula(n.fid);
    let a = f.addr;
    match (n.m, f.array) {
        (HEAD, Some(_)) => format!("{{{}}}", a.a1()),
        (HEAD, None) => a.a1(),
        (m, Some((_, c))) => {
            xlcalc_core::address::CellAddr::new(a.sheet, a.row + m / c, a.col + m % c).a1()
        }
        (_, None) => a.a1(),
    }
}

fn dump(wb: crate::host::BookRef<'_>) -> String {
    let w = &wb.calc.state.walk;
    let v: Vec<String> = w
        .chain
        .iter()
        .filter(|n| live(wb, n.fid))
        .map(|&n| {
            let s = match w.state(n) {
                St::Clean => '0',
                St::Edited => 'f',
                St::Left => 'c',
                St::Failed => 'e',
                St::Pending => '3',
                St::Deferred => '4',
                St::Stored => '5',
            };
            format!("{}:{s}", label(wb, n))
        })
        .collect();
    v.join(" ")
}

fn pass(wb: &mut BookMut<'_>, start: usize, report: &mut RecalcReport) -> PassEnd {
    if wb.calc.options.walk_trace {
        eprintln!("@ start {start} {}", dump(wb.book()));
    }

    let len = wb.calc.state.walk.chain.len();
    let mut p = Pass {
        removed: FxHashSet::default(),
        reins: BTreeMap::new(),
        u: Vec::new(),
        in_u: FxHashSet::default(),
        slot: std::mem::take(&mut wb.calc.state.walk.slots),
        progress: false,
        circular: false,
    };

    let mut ahead: BinaryHeap<Reverse<usize>> = BinaryHeap::new();
    if legacy(wb.book()) {
        ahead.extend((start..len).map(Reverse));
    }
    for n in wb.calc.state.walk.st.candidates() {
        if wb.calc.state.walk.state(n) != St::Clean {
            if let Some(k) = p
                .slot
                .get(&wb.calc.state.walk.chain, n)
                .filter(|&k| k >= start)
            {
                ahead.push(Reverse(k));
            }
        }
    }
    let mut logged = wb.calc.state.walk.st.fresh.len();
    let mut last = None;
    while let Some(Reverse(i)) = ahead.pop() {
        if last == Some(i) {
            continue;
        }
        last = Some(i);
        let x = wb.calc.state.walk.chain[i];
        if p.removed.contains(&i) || !live(wb.book(), x.fid) {
            continue;
        }
        match wb.calc.state.walk.state(x) {
            St::Clean | St::Pending => {}
            St::Stored => wb.calc.state.walk.set(x, St::Clean),
            St::Deferred => {
                if p.in_u.contains(&Node::head(x.fid)) {
                    p.move_to_u(&wb.calc.state.walk.chain, x, St::Deferred);
                }
            }
            St::Edited | St::Left | St::Failed => root(wb, i, x, &mut p, report),
        }
        while logged < wb.calc.state.walk.st.fresh.len() {
            let n = wb.calc.state.walk.st.fresh[logged];
            logged += 1;
            if let Some(k) = p.slot.get(&wb.calc.state.walk.chain, n).filter(|&k| k > i) {
                ahead.push(Reverse(k));
            }
        }
    }
    let moved = !p.reins.is_empty() || !p.u.is_empty() || !p.removed.is_empty();
    let next = if moved {
        wb.calc.state.walk.perturbed = true;
        let chain = std::mem::take(&mut wb.calc.state.walk.chain);
        let mut out = Vec::with_capacity(len);
        for (k, &n) in chain.iter().enumerate() {
            if let Some(l) = p.reins.get(&k) {
                out.extend(l);
            }
            if !p.removed.contains(&k) {
                out.push(n);
            }
        }
        let next = out.len();
        for &(n, s) in &p.u {
            out.push(n);
            wb.calc.state.walk.set(n, s);
            wb.calc.state.walk.aborts.remove(&n);
        }
        wb.calc.state.walk.chain = out;
        next
    } else {
        wb.calc.state.walk.slots = std::mem::take(&mut p.slot);
        len
    };
    if wb.calc.options.walk_trace {
        eprintln!(
            "@ end next={next} valid={} {}",
            !p.u.is_empty(),
            dump(wb.book())
        );
    }
    PassEnd {
        next,
        valid: !p.u.is_empty(),
        progress: p.progress,
        circular: p.circular,
    }
}

enum Ev {
    Ok,

    Circular,
    Pull(Node),
    Fail,
}

fn root(wb: &mut BookMut<'_>, i: usize, x: Node, p: &mut Pass, report: &mut RecalcReport) {
    let mut stack: Vec<(Node, St)> = Vec::new();

    let mut on_stack: FxHashSet<Node> = FxHashSet::default();
    loop {
        if let Some(&(t, St::Stored)) = stack.last() {
            wb.calc.state.walk.set(t, St::Clean);
            p.reinsert(&wb.calc.state.walk.chain, i, t);
            on_stack.remove(&t);
            stack.pop();
            continue;
        }
        let top = stack.last().map_or(x, |s| s.0);
        let ev = eval_node(wb, top, report);
        if let Some(areas) = wb.calc.state.walk.recorded.take() {
            let pushed = recorded_targets(wb.book(), &areas, top, &on_stack, &p.in_u);
            if wb.calc.options.walk_trace {
                let v: Vec<String> = pushed.iter().map(|&t| label(wb.book(), t)).collect();
                eprintln!("  | {}? record +{}", label(wb.book(), top), v.join(" +"));
            }
            if !pushed.is_empty() {
                if stack.is_empty() {
                    stack.push((x, wb.calc.state.walk.state(x)));
                    on_stack.insert(x);
                    wb.calc.state.walk.set(x, St::Pending);
                }
                for t in pushed {
                    wb.calc.state.walk.bump(top);
                    stack.push((t, wb.calc.state.walk.state(t)));
                    on_stack.insert(t);
                    wb.calc.state.walk.set(t, St::Pending);
                }
                continue;
            }
            if !stack.is_empty() {
                continue;
            }
        }
        if wb.calc.options.walk_trace {
            let what = match &ev {
                Ev::Ok => String::new(),
                Ev::Circular => "?circ".into(),
                Ev::Pull(t) => format!("? +{}", label(wb.book(), *t)),
                Ev::Fail => "? fail".into(),
            };
            eprintln!("  | {}{what}", label(wb.book(), top));
        }
        match ev {
            Ev::Ok => {
                p.progress = true;
                wb.calc.state.walk.set(top, St::Clean);
                if stack.is_empty() {
                    return;
                }
                p.reinsert(&wb.calc.state.walk.chain, i, top);
                on_stack.remove(&top);
                stack.pop();
                if stack.is_empty() {
                    return;
                }
            }
            Ev::Circular => {
                p.progress = true;
                p.circular = true;
                if stack.is_empty() {
                    return;
                }

                p.reinsert(&wb.calc.state.walk.chain, i, top);
                on_stack.remove(&top);
                stack.pop();
                if stack.is_empty() {
                    return;
                }
            }
            Ev::Pull(t) if t != x && !on_stack.contains(&t) => {
                if stack.is_empty() {
                    stack.push((x, wb.calc.state.walk.state(x)));
                    on_stack.insert(x);
                    wb.calc.state.walk.set(x, St::Pending);
                }
                if wb.calc.state.walk.state(t) == St::Stored {
                    wb.calc.state.walk.set(t, St::Clean);
                    p.reinsert(&wb.calc.state.walk.chain, i, t);
                    continue;
                }
                stack.push((t, wb.calc.state.walk.state(t)));
                on_stack.insert(t);
                wb.calc.state.walk.set(t, St::Pending);
            }
            Ev::Pull(_) | Ev::Fail => {
                if stack.is_empty() {
                    let s = wb.calc.state.walk.state(x);
                    if matches!(s, St::Edited | St::Left) {
                        p.move_to_u(&wb.calc.state.walk.chain, x, s);
                    }
                    wb.calc.state.walk.set(x, St::Failed);
                    return;
                }
                p.unwind(&mut stack, wb);
                return;
            }
        }
    }
}

fn eval_node(wb: &mut BookMut<'_>, n: Node, report: &mut RecalcReport) -> Ev {
    let fid = n.fid;
    let block = members(wb.book(), fid);
    let record = !wb.calc.state.walk.aborts.is_empty() && wb.calc.state.walk.start_recording(n);
    let (value, interrupt, observed, target, addr, tally, recorded) = {
        let f = wb.model.formula(fid);
        let addr = f.addr;
        let mut ctx = EvalCtx::for_formula(&*wb, addr, fid);
        ctx.walk = true;
        ctx.allow_partial = block.is_some();
        if record {
            ctx.record = Some(Recorded::default());
        }
        let v = eval_formula(&mut ctx, &f.formula.root);
        let mut recorded = ctx.record.take();
        if let Some(rec) = recorded.as_mut() {
            if ctx.interrupt.is_some() && rec.areas.is_empty() {
                scan_refs(&mut ctx, &f.formula.root, rec);
            }
        }
        let target = ctx.walk_target.or(ctx.walk_pend);
        let tally = ctx.tally.take();
        (
            v,
            ctx.interrupt,
            ctx.observed,
            target,
            addr,
            tally,
            recorded,
        )
    };
    wb.calc.stats.add(&tally);
    report.evaluated(addr.sheet);
    let w = &mut wb.calc.state.walk;
    w.recorded = None;
    if interrupt.is_some() {
        match recorded {
            Some(rec) if !rec.areas.is_empty() => w.recorded = Some(rec.areas),
            _ => w.bump(n),
        }
    }
    match interrupt {
        Some(Interrupt::Pending(_)) => return target.map_or(Ev::Fail, Ev::Pull),
        Some(Interrupt::Cycle(_)) => return Ev::Fail,
        None => {}
    }
    crate::calc::note_host_volatile(wb, fid, observed.host_volatile);
    let read_spill = observed.read_spill && !observed.spill_masked;
    match block {
        None => store_formula(wb, n, value, read_spill, report),
        Some((rows, cols)) if n.m == HEAD => {
            store_header(wb, fid, value, (rows, cols), read_spill, report)
        }
        Some((rows, cols)) => {
            let ev = store_member(wb, n, value, (rows, cols), report);
            if matches!(ev, Ev::Ok) && read_spill {
                wb.model.note_formula_value(fid);
                wb.model.hot_mut(fid).spill_src = true;
                wb.calc.state.walk.spill_nodes.push(n);
            }
            ev
        }
    }
}

fn scan_refs(ctx: &mut EvalCtx<'_>, root: &xlcalc_formula::formula::Node, rec: &mut Recorded) {
    let mut refs = Vec::new();
    xlcalc_formula::formula::walk(root, &mut |n| {
        if let xlcalc_formula::formula::Node::Ref(s, c) = n {
            refs.push((s, c));
        }
    });
    for (s, c) in refs {
        if let Operand::Ref(r) = crate::eval::refs::resolve(ctx, s, c) {
            rec.add(r.areas());
        }
    }
}

fn recorded_targets(
    wb: crate::host::BookRef<'_>,
    areas: &[Area],
    top: Node,
    on_stack: &FxHashSet<Node>,
    in_u: &FxHashSet<Node>,
) -> Vec<Node> {
    let w = &wb.calc.state.walk;
    let mut out = Vec::new();
    let mut seen: FxHashSet<Node> = FxHashSet::default();
    let mut cells: Vec<(u32, u32, Node)> = Vec::new();
    for a in areas {
        let Some(sh) = wb.model.sheet(a.sheet) else {
            continue;
        };
        cells.clear();

        sh.dirty.in_rect(&a.rect, |r, c| {
            if let Some(Entry::Formula(h)) = sh.cells.get(r, c) {
                cells.push((r, c, node_at(wb, *h, r, c)));
            }
        });

        for &n in w.st.members.keys() {
            let (s, cell) = node_area(wb, n);
            if s == a.sheet && a.rect.contains(cell.r0, cell.c0) {
                cells.push((cell.r0, cell.c0, n));
            }
        }
        cells.sort_unstable();
        cells.dedup_by_key(|x| (x.0, x.1));
        for &(_, _, n) in &cells {
            if !live(wb, n.fid) {
                continue;
            }
            let Some((t, true)) = read_target(wb, n) else {
                continue;
            };
            if t != top && !on_stack.contains(&t) && !in_u.contains(&t) && seen.insert(t) {
                out.push(t);
            }
        }
    }
    out
}

fn store_formula(
    wb: &mut BookMut<'_>,
    n: Node,
    value: Value,
    read_spill: bool,
    report: &mut RecalcReport,
) -> Ev {
    let fid = n.fid;
    let (addr, old) = {
        let f = wb.model.formula(fid);
        (f.addr, f.spill)
    };
    wb.calc.state.read_spill = read_spill;
    crate::calc::store_result(wb, fid, value, report);
    let new = wb.model.formula(fid).spill;
    if old == new || wb.model.formula(fid).array.is_some() {
        return Ev::Ok;
    }

    wb.calc.state.walk.set(n, St::Clean);
    let mut cells = Vec::new();
    for r in [old, new].into_iter().flatten() {
        if r.rows() as u64 * r.cols() as u64 > 4096 {
            cells.push(r);
            continue;
        }
        for row in r.r0..=r.r1 {
            for col in r.c0..=r.c1 {
                if (row, col) != (addr.row, addr.col) {
                    cells.push(Rect::cell(row, col));
                }
            }
        }
    }
    fail_readers(wb, addr.sheet, cells);
    let circular = wb.calc.state.walk.state(n) == St::Failed
        || new.is_some_and(|r| reads_area(wb.book(), fid, addr.sheet, &r, (addr.row, addr.col)));
    if circular {
        wb.calc.state.walk.set(n, St::Failed);
        Ev::Circular
    } else {
        Ev::Ok
    }
}

fn reads_area(
    wb: crate::host::BookRef<'_>,
    fid: FormulaId,
    sheet: SheetId,
    rect: &Rect,
    anchor: (u32, u32),
) -> bool {
    wb.model.formula(fid).precedents.iter().any(|p| match p {
        Prec::Cell(s, r, c) => *s == sheet && rect.contains(*r, *c) && (*r, *c) != anchor,
        Prec::Range(s, pr) => {
            *s == sheet && pr.intersects(rect) && !(pr.is_cell() && (pr.r0, pr.c0) == anchor)
        }
        Prec::Name(_) => false,
    })
}

fn fail_readers(wb: &mut BookMut<'_>, sheet: SheetId, cells: Vec<Rect>) {
    let mut work: Vec<(SheetId, Rect)> = cells.into_iter().map(|r| (sheet, r)).collect();
    let mut done: FxHashSet<FormulaId> = FxHashSet::default();
    let mut deps = Vec::new();
    while let Some((s, r)) = work.pop() {
        deps.clear();
        wb.calc.graph.dependents_of_rect(s, &r, &mut deps);
        if let Some(sh) = wb.model.sheet(s) {
            deps.extend(sh.spills.anchors_wanting_rect(&r));
        }
        for &d in &deps {
            if !live(wb.book(), d) || !done.insert(d) {
                continue;
            }
            for n in nodes_of(wb.book(), d) {
                if !matches!(wb.calc.state.walk.state(n), St::Deferred | St::Pending) {
                    wb.calc.state.walk.set(n, St::Failed);
                }
            }
            work.push(formula_area(wb.book(), d));
        }
    }
}

fn formula_area(wb: crate::host::BookRef<'_>, fid: FormulaId) -> (SheetId, Rect) {
    let f = wb.model.formula(fid);
    let (row, col) = (f.addr.row, f.addr.col);
    let rect = match (f.array, f.spill) {
        (Some((rows, cols)), _) => Rect::new(row, col, row + rows - 1, col + cols - 1),
        (None, Some(spill)) => spill,
        (None, None) => Rect::cell(row, col),
    };
    (f.addr.sheet, rect)
}

fn is_circ(v: &Value) -> bool {
    matches!(v, Value::Error(XlError::CIRC))
}

fn store_header(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    value: Value,
    (rows, cols): (u32, u32),
    read_spill: bool,
    report: &mut RecalcReport,
) -> Ev {
    let Value::Array(new) = crate::cse_eval::lift_to_block_circ(value, rows, cols) else {
        return Ev::Fail;
    };
    if new.data.iter().all(is_circ) {
        return Ev::Fail;
    }
    let old = match crate::cse_eval::lift_to_block(wb.model.formula(fid).value.clone(), rows, cols)
    {
        Value::Array(a) => a.data.clone(),
        _ => vec![Value::Number(0.0); new.data.len()],
    };
    let mask: Vec<bool> = new.data.iter().map(is_circ).collect();
    let data = new
        .data
        .iter()
        .zip(old.iter())
        .map(|(n, o)| match n {
            Value::Error(XlError::CIRC) => match o {
                Value::Blank | Value::Error(XlError::CIRC) => Value::Number(0.0),
                o => o.clone(),
            },
            n => n.clone(),
        })
        .collect();
    wb.calc.state.read_spill = read_spill;
    crate::calc::store_result(wb, fid, Array::new(rows, cols, data).into_value(), report);
    for (m, failed) in mask.into_iter().enumerate() {
        let s = if failed { St::Edited } else { St::Stored };
        wb.calc.state.walk.set(Node { fid, m: m as u32 }, s);
    }
    Ev::Ok
}

fn store_member(
    wb: &mut BookMut<'_>,
    n: Node,
    value: Value,
    (rows, cols): (u32, u32),
    report: &mut RecalcReport,
) -> Ev {
    let fid = n.fid;
    let Value::Array(new) = crate::cse_eval::lift_to_block_circ(value, rows, cols) else {
        return Ev::Fail;
    };
    let Some(v) = new.data.get(n.m as usize).cloned() else {
        return Ev::Fail;
    };
    if is_circ(&v) {
        return member_target(wb.book(), fid, n.m / cols, n.m % cols);
    }
    let addr = wb.model.formula(fid).addr;
    let i = n.m as usize;

    let mut cur = std::mem::replace(&mut wb.model.formula_mut(fid).value, Value::Blank);
    if let Value::Array(a) = &mut cur {
        if a.rows == rows && a.cols == cols && !a.lam_blank && !a.scalar_slice {
            if !a.data[i].same_as(&v) {
                report.changed.push(addr);
            }
            Arc::make_mut(a).data[i] = v;
            wb.model.formula_mut(fid).value = cur;
            return Ev::Ok;
        }
    }
    let mut data = match crate::cse_eval::lift_to_block(cur, rows, cols) {
        Value::Array(a) => a.data.clone(),
        _ => vec![Value::Number(0.0); (rows * cols) as usize],
    };
    if !data[i].same_as(&v) {
        report.changed.push(addr);
    }
    data[i] = v;
    wb.model.formula_mut(fid).value = Array::new(rows, cols, data).into_value();
    Ev::Ok
}

fn member_target(wb: crate::host::BookRef<'_>, fid: FormulaId, i: u32, j: u32) -> Ev {
    for p in &wb.model.formula(fid).precedents {
        let (s, r, c) = match p {
            Prec::Cell(s, r, c) => (*s, *r, *c),
            Prec::Range(s, rect) => {
                let ri = if rect.rows() == 1 { 0 } else { i };
                let cj = if rect.cols() == 1 { 0 } else { j };
                if ri >= rect.rows() || cj >= rect.cols() {
                    continue;
                }
                (*s, rect.r0 + ri, rect.c0 + cj)
            }
            Prec::Name(_) => continue,
        };
        let Some(sh) = wb.model.sheet(s) else {
            continue;
        };
        let g = match sh.cells.get(r, c) {
            Some(Entry::Formula(g)) => *g,
            Some(Entry::Const(_)) => continue,
            None => match sh.spills.owner_of(r, c) {
                Some(g) => g,
                None => continue,
            },
        };
        if let Some((t, pull)) = read_target(wb, node_at(wb, g, r, c)) {
            return if pull { Ev::Pull(t) } else { Ev::Fail };
        }
    }
    Ev::Fail
}

fn finish(wb: &mut BookMut<'_>) {
    wb.calc.state.circular.clear();
    wb.calc.state.walk.aborts.clear();
    wb.calc.state.walk.recorded = None;

    let mut left = if legacy(wb.book()) {
        usize::MAX
    } else {
        wb.calc.state.walk.st.nonclean
    };
    let len = wb.calc.state.walk.chain.len();
    let mut i = 0;
    while left > 0 && i < len {
        let n = wb.calc.state.walk.chain[i];
        i += 1;
        if wb.calc.state.walk.state(n) != St::Clean {
            left = left.saturating_sub(1);
            if live(wb.book(), n.fid) {
                wb.calc.state.circular.insert(n.fid);
                crate::calc::note_circular(wb, n.fid);
            }
        }
    }
    for fid in std::mem::take(&mut wb.calc.state.spill_dirty) {
        if !live(wb.book(), fid) || wb.calc.state.circular.contains(&fid) {
            continue;
        }
        for n in nodes_of(wb.book(), fid) {
            wb.calc.state.walk.set(n, St::Left);
        }
    }
    for n in std::mem::take(&mut wb.calc.state.walk.spill_nodes) {
        if live(wb.book(), n.fid) && !wb.calc.state.circular.contains(&n.fid) {
            wb.calc.state.walk.set(n, St::Left);
        }
    }

    let nodes = if legacy(wb.book()) {
        wb.calc.state.walk.chain.clone()
    } else {
        wb.calc.state.walk.st.candidates()
    };
    let mut fids: Vec<FormulaId> = nodes.into_iter().map(|n| n.fid).collect();
    fids.append(&mut wb.calc.state.walk.ran_dirty);
    fids.sort_unstable();
    fids.dedup();
    for fid in fids {
        if !live(wb.book(), fid) || !wb.calc.state.walk.ident.contains(fid) {
            continue;
        }
        let want = !all_clean(wb.book(), fid);
        wb.set_dirty(fid, want);
    }
    wb.calc.state.walk.st.prune();
    if wb.calc.options.walk_check {
        let mut seen = rustc_hash::FxHashSet::default();
        for &n in &wb.calc.state.walk.chain {
            if live(wb.book(), n.fid) && seen.insert(n.fid) {
                assert_eq!(
                    wb.model.hot(n.fid).dirty,
                    !all_clean(wb.book(), n.fid),
                    "walk: a dirty flag out of step at the end"
                );
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Default)]
    struct OldStates(FxHashMap<Node, St>);

    impl OldStates {
        fn get(&self, n: Node) -> St {
            self.0.get(&n).copied().unwrap_or(St::Clean)
        }

        fn set(&mut self, n: Node, s: St) {
            if s == St::Clean {
                self.0.remove(&n);
            } else {
                self.0.insert(n, s);
            }
        }
    }

    struct Lcg(u64);
    impl Lcg {
        fn next(&mut self, n: u32) -> u32 {
            self.0 = self
                .0
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            ((self.0 >> 33) % n as u64) as u32
        }
    }

    #[test]
    fn dense_states_match_the_hash_map() {
        let all = [
            St::Clean,
            St::Edited,
            St::Left,
            St::Failed,
            St::Pending,
            St::Deferred,
            St::Stored,
        ];
        for (seed, fids) in [(1u64, 6u32), (2, 200), (3, 5000)] {
            let mut g = Lcg(seed);
            let (mut new, mut old) = (States::default(), OldStates::default());
            for step in 0..30_000 {
                let fid = g.next(fids);
                let m = if g.next(3) == 0 { g.next(4) } else { HEAD };
                let n = Node { fid, m };
                if g.next(200) == 0 {
                    let (modulus, rest) = (g.next(5) + 2, g.next(2));
                    new.retain_formulas(|f| f % modulus != rest);
                    old.0.retain(|n, _| n.fid % modulus != rest);
                } else {
                    let s = all[g.next(7) as usize];
                    new.set(n, s);
                    old.set(n, s);
                }
                assert_eq!(new.any_nonclean(), !old.0.is_empty());
                assert_eq!(new.get(n), old.get(n));
                if step % 500 == 0 {
                    let mut a = new.nodes();
                    let mut b: Vec<Node> = old.0.keys().copied().collect();
                    a.sort_by_key(|n| (n.fid, n.m));
                    b.sort_by_key(|n| (n.fid, n.m));
                    assert_eq!(a, b);
                    for fid in 0..fids {
                        for m in [HEAD, 0, 1, 2, 3] {
                            let n = Node { fid, m };
                            assert_eq!(new.get(n), old.get(n));
                        }
                    }
                }
            }
        }
    }
}
