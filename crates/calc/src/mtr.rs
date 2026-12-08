use crate::calc::{note_host_volatile, store_result, PlainRoot};
use crate::eval::{eval_formula, EvalCtx, Interrupt};
use crate::host::BookMut;
use rustc_hash::{FxHashMap, FxHashSet};
use std::collections::BTreeMap;
use xlcalc_core::Value;
use xlcalc_formula::formula::{CRef, Node, SheetRef};
use xlcalc_model::workbook::{Entry, FormulaId, RecalcReport};

#[derive(Clone, Copy, Default)]
struct Slot {
    born: i64,

    level: u32,

    scanned: bool,

    nts: u8,

    host: u8,
}

#[derive(Default)]
pub struct MtrState {
    slots: Vec<Slot>,

    host: (usize, u16),
}

impl MtrState {
    fn get(&self, born: i64, fid: FormulaId) -> Slot {
        match self.slots.get(fid as usize) {
            Some(s) if s.born == born => *s,
            _ => Slot {
                born,
                ..Slot::default()
            },
        }
    }

    fn put(&mut self, fid: FormulaId, s: Slot) {
        let i = fid as usize;
        if self.slots.len() <= i {
            self.slots.resize(i + 1, Slot::default());
        }
        self.slots[i] = s;
    }
}

pub fn merge_levels(wb: &mut BookMut<'_>) {
    for s in &mut wb.calc.state.mtr.slots {
        s.level = 0;
    }
    if wb.model.settings.multi_threaded {
        if let Some(order) = crate::walk::chain_fids(wb.book()) {
            wb.chain_reset(&order);
        }
    }
}

fn level(wb: crate::host::BookRef<'_>, fid: FormulaId) -> u32 {
    let born = wb.model.cold(fid).born;
    wb.calc.state.mtr.get(born, fid).level
}

fn set_level(wb: &mut BookMut<'_>, fid: FormulaId, level: u32) {
    let born = wb.model.cold(fid).born;
    let mut s = wb.calc.state.mtr.get(born, fid);
    if s.level != level || s.born != born {
        s.level = level;
        wb.calc.state.mtr.put(fid, s);
    }
}

fn first_scan(wb: &mut BookMut<'_>, fid: FormulaId) -> bool {
    let born = wb.model.cold(fid).born;
    let mut s = wb.calc.state.mtr.get(born, fid);
    if s.scanned {
        return false;
    }
    s.scanned = true;
    wb.calc.state.mtr.put(fid, s);
    true
}

pub fn wanted(wb: crate::host::BookRef<'_>) -> bool {
    if !wb.model.settings.multi_threaded
        || wb.calc.options.no_mtr
        || wb.calc.function_host.is_none()
        || wb.calc.state.bound.is_some()
    {
        return false;
    }
    let pass = wb.calc.state.pass;
    wb.calc.state.dirty_list.iter().any(|&f| {
        wb.model
            .hot
            .get(f as usize)
            .is_some_and(|h| h.live && h.dirty && h.circular_pass != pass)
            && crate::host::calls_host(wb, &wb.model.formula(f).formula)
    })
}

fn main_thread(wb: &mut BookMut<'_>, fid: FormulaId) -> bool {
    let born = wb.model.cold(fid).born;
    let mut s = wb.calc.state.mtr.get(born, fid);
    if s.host == 0 {
        let f = wb.model.formula(fid);
        s.host = 1 + u8::from(crate::host::calls_host(wb.book(), &f.formula));
        wb.calc.state.mtr.put(fid, s);
    }
    if s.host == 2 {
        return true;
    }
    if s.nts != 0 {
        return s.nts == 2;
    }
    let f = wb.model.formula(fid);
    let mut cacheable = true;
    let hit = nts_node(wb.book(), &f.formula.root, f.addr.sheet, 0, &mut cacheable);
    if cacheable {
        s.nts = 1 + u8::from(hit);
        wb.calc.state.mtr.put(fid, s);
    }
    hit
}

fn main_known(s: Slot) -> Option<bool> {
    match (s.host, s.nts) {
        (2, _) => Some(true),
        (1, 1 | 2) => Some(s.nts == 2),
        _ => None,
    }
}

static NTS_FN: std::sync::LazyLock<Vec<u8>> = std::sync::LazyLock::new(|| {
    (0..xlcalc_formula::meta::count())
        .map(|i| {
            let name = crate::functions::def(i as xlcalc_formula::meta::FuncId).name;
            if xlcalc_formula::meta::MAIN_THREAD_FNS.contains(&name) {
                1
            } else {
                match name {
                    "ADDRESS" => 2,
                    "CELL" => 3,
                    _ => 0,
                }
            }
        })
        .collect()
});

fn nts_node(
    wb: crate::host::BookRef<'_>,
    node: &Node,
    sheet: xlcalc_core::address::SheetId,
    depth: usize,
    cacheable: &mut bool,
) -> bool {
    if depth > 8 {
        return false;
    }
    let mut hit = false;
    xlcalc_formula::formula::walk(node, &mut |n| {
        if hit {
            return;
        }
        match n {
            Node::Func { id, args } => {
                hit = match NTS_FN.get(*id as usize).copied().unwrap_or(0) {
                    1 => true,
                    2 => args.get(4).is_some_and(|a| !matches!(a, Node::Missing)),
                    3 => {
                        *cacheable = false;
                        cell_on_main(args, sheet)
                    }
                    _ => false,
                };
            }
            Node::Name { key, sheet: at, .. } => {
                *cacheable = false;
                let def = match at {
                    Some(SheetRef::Sheet(id)) => wb
                        .model
                        .names
                        .get(key, Some(*id))
                        .or_else(|| wb.model.names.get(key, None)),
                    Some(_) => None,
                    None => wb.model.names.lookup(key, sheet),
                };
                hit =
                    def.is_some_and(|d| nts_node(wb, &d.formula.root, sheet, depth + 1, cacheable));
            }
            _ => {}
        }
    });
    hit
}

fn cell_on_main(args: &[Node], sheet: xlcalc_core::address::SheetId) -> bool {
    let Some(Node::Lit(xlcalc_core::Value::Text(t))) = args.first().map(Node::unwrap_ws) else {
        return false;
    };
    let t = t.to_ascii_lowercase();
    match t.as_str() {
        "format" | "width" => true,
        "address" => match args.get(1).map(Node::unwrap_ws) {
            None | Some(Node::Missing) => true,
            Some(Node::Ref(SheetRef::Sheet(s), _)) => *s != sheet,
            Some(Node::Ref(SheetRef::Span(..), _)) => true,
            _ => false,
        },
        _ => false,
    }
}

fn scan(wb: crate::host::BookRef<'_>, fid: FormulaId) -> Option<FormulaId> {
    fn go(
        wb: crate::host::BookRef<'_>,
        fid: FormulaId,
        n: &Node,
        value: bool,
        depth: usize,
    ) -> Option<FormulaId> {
        use xlcalc_parser::ast::BinOp;
        if depth > 64 {
            return None;
        }
        match n {
            Node::Ref(sr, CRef::Cell { row, col }) if value => {
                let host = wb.model.formula(fid).addr;
                let sheet = match sr {
                    SheetRef::Current | SheetRef::Own => host.sheet,
                    SheetRef::Sheet(s) => *s,
                    _ => return None,
                };
                let r = row.resolve(host.row, xlcalc_core::address::MAX_ROWS, false)?;
                let c = col.resolve(host.col, xlcalc_core::address::MAX_COLS, false)?;
                let Some(Entry::Formula(g)) = wb.model.sheet(sheet)?.cells.get(r, c) else {
                    return None;
                };
                let h = wb.model.hot(*g);
                (*g != fid && h.dirty && h.circular_pass != wb.calc.state.pass).then_some(*g)
            }
            Node::Ws { node, .. } => go(wb, fid, node, value, depth + 1),
            Node::Paren(x) => go(wb, fid, x, value, depth + 1),
            Node::Unary(_, x) | Node::Percent(x) => go(wb, fid, x, true, depth + 1),
            Node::Binary(BinOp::Range | BinOp::Union | BinOp::Intersect, a, b) => {
                go(wb, fid, a, false, depth + 1).or_else(|| go(wb, fid, b, false, depth + 1))
            }
            Node::Binary(_, a, b) => {
                go(wb, fid, a, true, depth + 1).or_else(|| go(wb, fid, b, true, depth + 1))
            }
            Node::Func { id, args } => {
                let def = crate::functions::def(*id);
                args.iter().enumerate().find_map(|(i, a)| {
                    let v = def.param_class(i) == xlcalc_formula::meta::ParamClass::Value;
                    go(wb, fid, a, v, depth + 1)
                })
            }
            _ => None,
        }
    }
    let f = wb.model.formula(fid);
    go(wb, fid, &f.formula.root, true, 0)
}

enum Outcome {
    Stored,

    Waits(FormulaId),

    Left,
}

struct Lanes {
    on: bool,

    plain: bool,

    forward: bool,

    prev: Option<FormulaId>,
}

impl Lanes {
    fn new(wb: crate::host::BookRef<'_>) -> Self {
        let o = &wb.calc.options;
        let on = !o.legacy_sched && !o.no_mtr_lanes;
        let plain =
            on && !o.no_plain_root && !o.no_plain_store && !wb.model.precision_as_displayed();
        Lanes {
            on,
            plain,
            forward: plain && !o.no_forward && !o.no_fast_scalar,
            prev: None,
        }
    }
}

fn store_lane(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    v: Value,
    report: &mut RecalcReport,
) -> Outcome {
    report.evaluated(wb.model.formula(fid).addr.sheet);
    note_host_volatile(wb, fid, None);
    wb.calc.state.read_spill = false;
    store_result(wb, fid, v, report);
    Outcome::Stored
}

fn eval_swept(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    report: &mut RecalcReport,
    lanes: &mut Lanes,
) -> Outcome {
    let prev = lanes.prev.take();
    if lanes.on {
        if let Some(v) = wb.calc.state.pre.take(fid, &wb.calc.state.rng) {
            wb.calc.stats.mtr_ahead += 1;
            return store_lane(wb, fid, v, report);
        }
    }
    if lanes.plain {
        match crate::calc::plain_root(wb, fid, prev, report) {
            PlainRoot::Done => {
                lanes.prev = lanes.forward.then_some(fid);
                return Outcome::Stored;
            }
            PlainRoot::Lane(Some((v, false))) => return store_lane(wb, fid, v, report),

            PlainRoot::Lane(_) => return eval_once(wb, fid, report),
            PlainRoot::Declined => {}
        }
    }
    if lanes.on {
        let r = crate::calc_fast::try_eval_branchy(wb.book(), fid);
        wb.calc.stats.fast_hits += r.is_some() as u64;
        match r {
            Some((v, false)) => return store_lane(wb, fid, v, report),
            Some(_) => return eval_once(wb, fid, report),
            None => {}
        }
        if let Some(v) = crate::calc::volatile_root(wb, fid) {
            return store_lane(wb, fid, v, report);
        }
    }
    eval_once(wb, fid, report)
}

fn eval_once(wb: &mut BookMut<'_>, fid: FormulaId, report: &mut RecalcReport) -> Outcome {
    let pass = wb.calc.state.pass;
    let (value, interrupt, observed, tally) = {
        let f = wb.model.formula(fid);
        let mut ctx = EvalCtx::for_formula(&*wb, f.addr, fid);
        ctx.own = f.array.map(|_| fid);
        ctx.allow_partial = false;
        let v = eval_formula(&mut ctx, &f.formula.root);
        let tally = ctx.tally.take();
        (v, ctx.interrupt, ctx.observed, tally)
    };
    wb.calc.stats.add(&tally);
    report.evaluated(wb.model.formula(fid).addr.sheet);
    if observed.read_own || observed.active_cse.is_some() || observed.partial {
        return Outcome::Left;
    }
    match interrupt {
        None => {
            wb.calc.state.read_spill = observed.read_spill && !observed.spill_masked;
            note_host_volatile(wb, fid, observed.host_volatile);
            store_result(wb, fid, value, report);
            if observed.read_dirty {
                wb.calc.state.bound_stale.push(fid);
            }
            Outcome::Stored
        }
        Some(Interrupt::Pending(g))
            if g != fid && {
                let h = wb.model.hot(g);
                h.live && h.dirty && h.circular_pass != pass
            } =>
        {
            Outcome::Waits(g)
        }
        Some(_) => Outcome::Left,
    }
}

struct Marks(Vec<u8>);

const OUT: u8 = 1;

const LEFT: u8 = 2;

const MAIN_KNOWN: u8 = 4;

const MAIN: u8 = 8;

const MOVED: u8 = 16;

impl Marks {
    fn has(&self, f: FormulaId, bit: u8) -> bool {
        self.0.get(f as usize).is_some_and(|m| m & bit != 0)
    }

    fn set(&mut self, f: FormulaId, bit: u8, on: bool) {
        let i = f as usize;
        if self.0.len() <= i {
            self.0.resize(i + 1, 0);
        }
        if on {
            self.0[i] |= bit;
        } else {
            self.0[i] &= !bit;
        }
    }
}

fn setup(
    wb: &mut BookMut<'_>,
    marks: &mut Marks,
) -> (Vec<FormulaId>, BTreeMap<u32, Vec<FormulaId>>) {
    let pass = wb.calc.state.pass;

    let host = wb.calc.function_host.as_ref().map_or((0, 0), |h| {
        (
            std::sync::Arc::as_ptr(h).cast::<u8>() as usize,
            wb.calc.host_epoch,
        )
    });
    let st = &mut wb.calc.state.mtr;
    if st.host != host {
        st.host = host;
        for s in &mut st.slots {
            s.host = 0;
        }
    }
    let mut set: Vec<FormulaId> = wb
        .calc
        .state
        .dirty_list
        .iter()
        .copied()
        .filter(|&f| {
            wb.model
                .hot
                .get(f as usize)
                .is_some_and(|h| h.live && h.dirty && h.circular_pass != pass)
        })
        .collect();
    set.sort_unstable();
    set.dedup();
    let mut keyed: Vec<(u32, i64, FormulaId)> = Vec::with_capacity(set.len());
    for &f in &set {
        let s = wb.calc.state.mtr.get(wb.model.cold(f).born, f);
        if let Some(m) = main_known(s) {
            marks.set(f, MAIN_KNOWN, true);
            marks.set(f, MAIN, m);
        }
        keyed.push((s.level, wb.model.hot(f).seq, f));
    }
    keyed.sort_unstable_by_key(|&(l, seq, _)| (l, seq));
    let mut by_level: BTreeMap<u32, Vec<FormulaId>> = BTreeMap::new();
    for (l, _, f) in keyed {
        match by_level.last_entry() {
            Some(mut e) if *e.key() == l => e.get_mut().push(f),
            _ => {
                by_level.insert(l, vec![f]);
            }
        }
    }
    (set, by_level)
}

const AHEAD_MIN: usize = 2048;

fn ahead(wb: &mut BookMut<'_>, set: &[FormulaId], marks: &mut Marks, lanes: &Lanes) {
    use rayon::prelude::*;
    if !lanes.on || set.len() < AHEAD_MIN || wb.model.settings.threads == 1 {
        return;
    }
    let mut cand = Vec::with_capacity(set.len());
    for &f in set {
        if !marks.has(f, MAIN_KNOWN) {
            let m = main_thread(wb, f);
            marks.set(f, MAIN_KNOWN, true);
            marks.set(f, MAIN, m);
        }
        let fm = wb.model.formula(f);
        if !marks.has(f, MAIN) && !fm.formula.volatile && fm.array.is_none() {
            cand.push(f);
        }
    }
    if cand.len() < AHEAD_MIN {
        return;
    }
    let book = wb.book();
    let values: Vec<(FormulaId, Value)> = cand
        .par_iter()
        .with_min_len(256)
        .map_init(
            || {
                (
                    crate::functions::textfmt::FormatCache::default(),
                    xlcalc_core::x87::Scope::enter(),
                )
            },
            |(formats, _), &f| match crate::calc_fast::try_eval_worker_branchy(book, f, formats) {
                Some((v, false)) if !matches!(v, Value::Array(_)) => Some((f, v)),
                _ => None,
            },
        )
        .flatten()
        .collect();
    let n = wb.model.formulas.len();
    wb.calc.state.pre.fill(values, n);
}

pub fn run(wb: &mut BookMut<'_>, report: &mut RecalcReport) {
    wb.calc.stats.mtr_passes += 1;
    let mut marks = Marks(vec![0; wb.model.formulas.len()]);
    let (set, mut by_level) = setup(wb, &mut marks);
    let mut lanes = Lanes::new(wb.book());
    ahead(wb, &set, &mut marks, &lanes);

    let prefetch = lanes.on && !wb.calc.state.hot_list;

    let mut children: FxHashMap<FormulaId, Vec<FormulaId>> = FxHashMap::default();

    let mut front: BTreeMap<u32, Vec<FormulaId>> = BTreeMap::new();
    let mut cur = 0u32;
    let mut last = 0u32;
    let mut last_list: Vec<FormulaId> = Vec::new();
    loop {
        let next = [by_level.keys().next(), front.keys().next()]
            .into_iter()
            .flatten()
            .copied()
            .filter(|&k| k >= cur)
            .min();
        let Some(k) = next else { break };
        let mut list: Vec<FormulaId> = front.remove(&k).unwrap_or_default();
        for &c in &list {
            marks.set(c, OUT, false);
            marks.set(c, MOVED, true);
            set_level(wb, c, k);
        }
        if let Some(rest) = by_level.remove(&k) {
            let placed: FxHashSet<FormulaId> = list.iter().copied().collect();
            list.extend(rest.into_iter().filter(|&f| {
                !marks.has(f, OUT)
                    && !(marks.has(f, MOVED) && (placed.contains(&f) || level(wb.book(), f) != k))
            }));
        }

        let mut queue: Vec<(FormulaId, FormulaId)> = Vec::new();
        if !children.is_empty() {
            for &p in &list {
                if let Some(rs) = children.remove(&p) {
                    queue.extend(rs.into_iter().map(|r| (r, p)));
                }
            }
        }
        loop {
            let mut stored = 0usize;
            let mut deferred = Vec::new();
            lanes.prev = None;
            let mut ahead_state = crate::calc_fast::PrefetchState::default();
            for (i, &f) in list.iter().enumerate() {
                if prefetch {
                    crate::calc_fast::prefetch_ahead(wb.book(), &list, i, &mut ahead_state);
                }
                if marks.has(f, OUT | LEFT) || !wb.model.hot(f).dirty {
                    continue;
                }
                if !marks.has(f, MAIN_KNOWN) {
                    let m = main_thread(wb, f);
                    marks.set(f, MAIN_KNOWN, true);
                    marks.set(f, MAIN, m);
                }
                if marks.has(f, MAIN) {
                    if first_scan(wb, f) {
                        if let Some(g) = scan(wb.book(), f) {
                            queue.push((f, g));
                            marks.set(f, OUT, true);
                            continue;
                        }
                    }
                    deferred.push(f);
                    continue;
                }
                match eval_swept(wb, f, report, &mut lanes) {
                    Outcome::Stored => stored += 1,
                    Outcome::Waits(g) => {
                        queue.push((f, g));
                        marks.set(f, OUT, true);
                    }
                    Outcome::Left => marks.set(f, LEFT, true),
                }
            }
            lanes.prev = None;
            for f in deferred {
                if !wb.model.hot(f).dirty {
                    continue;
                }
                let r = match lanes
                    .on
                    .then(|| crate::calc::volatile_root(wb, f))
                    .flatten()
                {
                    Some(v) => store_lane(wb, f, v, report),
                    None => eval_once(wb, f, report),
                };
                match r {
                    Outcome::Stored => stored += 1,
                    Outcome::Waits(g) => {
                        queue.push((f, g));
                        marks.set(f, OUT, true);
                    }
                    Outcome::Left => marks.set(f, LEFT, true),
                }
            }
            if queue.is_empty() {
                break;
            }

            let mut tops: FxHashMap<FormulaId, Vec<FormulaId>> = FxHashMap::default();
            for (r, p) in queue.drain(..) {
                if marks.has(p, OUT) {
                    children.entry(p).or_default().push(r);
                } else {
                    tops.entry(p).or_default().push(r);
                }
            }
            let mut merged = Vec::with_capacity(list.len());
            for &f in &list {
                if marks.has(f, OUT) {
                    continue;
                }
                merged.push(f);
                let Some(rs) = tops.remove(&f) else { continue };
                for &r in rs.iter().rev() {
                    wb.chain_after(r, f);
                }
                for r in rs {
                    marks.set(r, OUT, false);
                    marks.set(r, MOVED, true);
                    set_level(wb, r, k);
                    merged.push(r);
                    if let Some(cs) = children.remove(&r) {
                        for &c in cs.iter().rev() {
                            wb.chain_after(c, r);
                        }
                        front.entry(k + 1).or_default().extend(cs);
                    }
                }
            }

            for (p, rs) in tops {
                children.entry(p).or_default().extend(rs);
            }
            list = merged;
            if stored == 0 {
                break;
            }
        }
        last = k;
        last_list = list;
        cur = k + 1;
    }

    wb.calc.state.pre.clear();

    let mut rest: Vec<FormulaId> = set
        .into_iter()
        .filter(|&f| {
            let h = wb.model.hot(f);
            h.live && h.dirty
        })
        .collect();
    rest.sort_by_key(|&f| wb.model.hot(f).seq);
    let left: FxHashSet<FormulaId> = rest.iter().copied().collect();
    let first = last_list.iter().copied().find(|f| !left.contains(f));
    for f in rest {
        if let Some(first) = first {
            wb.chain_before(f, first);
        }
        set_level(wb, f, last);
    }
}
