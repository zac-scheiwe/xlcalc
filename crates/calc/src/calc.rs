use crate::workbook::Op;
use rustc_hash::FxHashSet;
use xlcalc_model::workbook::{Entry, FormulaId};

use crate::calc_state::CalcStats;
use crate::eval::{eval_formula, EvalCtx, Interrupt, ReadMode};
use crate::host::BookMut;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::{Array, Value, XlError};
use xlcalc_formula::formula::{CRef, Node, SheetRef};
use xlcalc_model::workbook::precs::Prec;

use xlcalc_model::workbook::RecalcReport;

#[derive(Default)]
pub struct Scratch {
    work: Vec<FormulaId>,
    deps: Vec<FormulaId>,
    pre: Vec<FormulaId>,
    stack: Vec<(FormulaId, bool)>,

    sorted: Vec<FormulaId>,
    kinds: Vec<(MarkKind, CellAddr)>,

    fanout: Vec<FormulaId>,
}

#[derive(Clone, Copy)]
struct DepEntry {
    dep: u32,

    sheet: u32,
    row: u32,
    col: u32,

    epoch: u64,
}

impl DepEntry {
    const NONE: u32 = u32::MAX;
    const MANY: u32 = u32::MAX - 1;
    const EMPTY: DepEntry = DepEntry {
        dep: DepEntry::MANY,
        sheet: u32::MAX,
        row: 0,
        col: 0,
        epoch: u64::MAX,
    };
}

#[derive(Default)]
pub struct DepCache {
    entries: Vec<DepEntry>,
}

pub fn dep_cache_follow(wb: &mut BookMut<'_>) {
    use crate::graph::LogEvent;
    let Some(log) = wb.calc.graph.take_log() else {
        return;
    };
    let now = wb.calc.graph.epoch();
    if log.overflow || log.from == now {
        return;
    }

    type ShiftArgs = (SheetId, bool, u32, i64, Option<(u32, u32)>);

    struct Seg {
        touches: Vec<(SheetId, Rect)>,
        bbox: Option<(SheetId, Rect)>,
        mixed: bool,
        shift: Option<ShiftArgs>,
    }
    let mut segs: Vec<Seg> = Vec::new();
    let mut cur = Seg {
        touches: Vec::new(),
        bbox: None,
        mixed: false,
        shift: None,
    };
    for ev in &log.events {
        match *ev {
            LogEvent::Touch(s, r) => {
                cur.touches.push((s, r));
                cur.bbox = match cur.bbox {
                    None if !cur.mixed => Some((s, r)),
                    Some((bs, b)) if bs == s => Some((
                        bs,
                        Rect::new(
                            b.r0.min(r.r0),
                            b.c0.min(r.c0),
                            b.r1.max(r.r1),
                            b.c1.max(r.c1),
                        ),
                    )),
                    _ => {
                        cur.mixed = true;
                        None
                    }
                };
            }
            LogEvent::Shift(s, rows, first, delta, limit) => {
                cur.shift = Some((s, rows, first, delta, limit));
                segs.push(std::mem::replace(
                    &mut cur,
                    Seg {
                        touches: Vec::new(),
                        bbox: None,
                        mixed: false,
                        shift: None,
                    },
                ));
            }
        }
    }
    segs.push(cur);
    for e in wb.calc.state.dep_cache.entries.iter_mut() {
        if e.epoch != log.from || e.dep == DepEntry::MANY {
            continue;
        }
        let (sheet, mut row, mut col) = (SheetId(e.sheet), e.row, e.col);
        let mut touched = false;
        'segs: for seg in &segs {
            let near = if seg.mixed {
                true
            } else {
                seg.bbox
                    .is_some_and(|(s, b)| s == sheet && b.contains(row, col))
            };
            if near
                && seg
                    .touches
                    .iter()
                    .any(|(s, r)| *s == sheet && r.contains(row, col))
            {
                touched = true;
                break 'segs;
            }
            if let Some((s, rows, first, delta, limit)) = seg.shift {
                if s == sheet {
                    let (along, across) = if rows {
                        (&mut row, col)
                    } else {
                        (&mut col, row)
                    };
                    let band = limit.is_none_or(|(a, b)| a <= across && across <= b);
                    if *along >= first && band {
                        *along = (*along as i64 + delta) as u32;
                    } else if band && delta < 0 && *along as i64 >= first as i64 + delta {
                        touched = true;
                        break 'segs;
                    }
                }
            }
        }

        if !touched {
            #[cfg(debug_assertions)]
            {
                let mut fresh = Vec::new();
                wb.calc
                    .graph
                    .dependents_of_cell(sheet, row, col, &mut fresh);
                let want: Vec<FormulaId> = if e.dep == DepEntry::NONE {
                    Vec::new()
                } else {
                    vec![e.dep]
                };
                assert_eq!(
                    fresh,
                    want,
                    "dependents cache carried from {:?} to {:?} by {:?}",
                    (e.sheet, e.row, e.col),
                    (row, col),
                    log.events
                );
            }
            e.row = row;
            e.col = col;
            e.epoch = now;
        }
    }
}

fn push_dependents(
    wb: &mut BookMut<'_>,
    f: FormulaId,
    addr: CellAddr,
    deps: &mut Vec<FormulaId>,
    out: &mut Vec<FormulaId>,
) {
    if wb.calc.options.legacy_sched {
        deps.clear();
        wb.calc
            .graph
            .dependents_of_cell(addr.sheet, addr.row, addr.col, deps);
        out.extend(deps.iter().copied());
        return;
    }
    let epoch = wb.calc.graph.epoch();
    let cache = &mut wb.calc.state.dep_cache;
    let i = f as usize;
    if cache.entries.len() <= i {
        cache
            .entries
            .resize(wb.model.formulas.len().max(i + 1), DepEntry::EMPTY);
    }
    let e = cache.entries[i];
    if e.epoch == epoch
        && (e.sheet, e.row, e.col) == (addr.sheet.0, addr.row, addr.col)
        && e.dep != DepEntry::MANY
    {
        #[cfg(debug_assertions)]
        {
            let mut fresh = Vec::new();
            wb.calc
                .graph
                .dependents_of_cell(addr.sheet, addr.row, addr.col, &mut fresh);
            let want: Vec<FormulaId> = if e.dep == DepEntry::NONE {
                Vec::new()
            } else {
                vec![e.dep]
            };
            debug_assert_eq!(fresh, want, "stale dependents cache for formula {f}");
        }
        if e.dep != DepEntry::NONE {
            out.push(e.dep);
        }
        return;
    }
    deps.clear();
    wb.calc
        .graph
        .dependents_of_cell(addr.sheet, addr.row, addr.col, deps);
    wb.calc.state.dep_cache.entries[i] = DepEntry {
        dep: match deps.len() {
            0 => DepEntry::NONE,
            1 => deps[0],
            _ => DepEntry::MANY,
        },
        sheet: addr.sheet.0,
        row: addr.row,
        col: addr.col,
        epoch,
    };
    out.extend(deps.iter().copied());
}

fn sort_by_key_exact(ids: &mut [u32], key: impl Fn(u32) -> i64 + Sync) {
    use rayon::prelude::*;
    if ids.len() < 2 {
        return;
    }

    let mut prev = key(ids[0]);
    let mut at = 1;
    while at < ids.len() {
        let k = key(ids[at]);
        if k <= prev {
            break;
        }
        prev = k;
        at += 1;
    }
    if at == ids.len() {
        return;
    }

    let par = ids.len() >= PARALLEL_MIN_DIRTY;
    let mut pairs: Vec<(i64, u32)> = if par {
        ids.par_iter().map(|&i| (key(i), i)).collect()
    } else {
        ids.iter().map(|&i| (key(i), i)).collect()
    };

    let clash = |w: &[(i64, u32)]| w[0].0 == w[1].0 && w[0].1 != w[1].1;
    let any_clash = |pairs: &[(i64, u32)]| {
        if par {
            pairs.par_windows(2).any(clash)
        } else {
            pairs.windows(2).any(clash)
        }
    };
    let ascending = if par {
        pairs.par_windows(2).all(|w| w[0].0 <= w[1].0)
    } else {
        pairs.windows(2).all(|w| w[0].0 <= w[1].0)
    };
    if ascending {
        if !any_clash(&pairs) {
            return;
        }
    } else if pairs.windows(2).all(|w| w[0].0 >= w[1].0) {
        if !any_clash(&pairs) {
            ids.reverse();
            return;
        }
    } else {
        if par {
            pairs.par_sort_unstable_by_key(|p| p.0);
        } else {
            pairs.sort_unstable_by_key(|p| p.0);
        }
        if !any_clash(&pairs) {
            for (slot, p) in ids.iter_mut().zip(&pairs) {
                *slot = p.1;
            }
            return;
        }
    }
    ids.sort_unstable_by_key(|&i| key(i));
}

fn sort_todo(
    wb: crate::host::BookRef<'_>,
    todo: &mut Vec<FormulaId>,
    filter: bool,
    par: bool,
) -> bool {
    use rayon::prelude::*;
    let key = |f: FormulaId| wb.model.hot(f).seq;
    let dirty = |f: FormulaId| wb.model.hot.get(f as usize).is_some_and(|h| h.dirty);
    let original = |todo: &mut Vec<FormulaId>| {
        if filter {
            todo.retain(|&f| dirty(f));
        }
        sort_by_key_exact(todo, key);
        todo.dedup();
        false
    };
    if todo.len() < PARALLEL_MIN_DIRTY || wb.calc.options.no_dense_sort {
        return original(todo);
    }

    let live_key = |f: FormulaId| {
        wb.model
            .hot
            .get(f as usize)
            .filter(|h| h.live)
            .map_or(i64::MIN, |h| h.seq)
    };
    let keep_dirty = |todo: &mut Vec<FormulaId>| {
        if !filter {
        } else if par {
            *todo = std::mem::take(todo)
                .into_par_iter()
                .filter(|&f| dirty(f))
                .collect();
        } else {
            todo.retain(|&f| dirty(f));
        }
    };
    if list_ascending(todo, live_key) {
        keep_dirty(todo);
        return false;
    }

    if list_ascending(todo, |f| live_key(f).saturating_neg()) {
        keep_dirty(todo);
        todo.reverse();
        return false;
    }
    let top = todo.iter().max().map_or(0, |&f| f as usize + 1);
    let mut bits = vec![0u64; top.div_ceil(64)];
    for &f in todo.iter() {
        bits[f as usize >> 6] |= 1 << (f & 63);
    }
    let mut pairs: Vec<(i64, FormulaId)> = Vec::with_capacity(todo.len());
    for (w, &word) in bits.iter().enumerate() {
        let mut b = word;
        while b != 0 {
            let f = (w as u32) << 6 | b.trailing_zeros();
            b &= b - 1;
            if !filter || dirty(f) {
                pairs.push((key(f), f));
            }
        }
    }

    let clash = |pairs: &[(i64, FormulaId)]| pairs.windows(2).any(|w| w[0].0 == w[1].0);
    if !pairs.windows(2).all(|w| w[0].0 < w[1].0) {
        if wb.model.settings.threads != 1 {
            pairs.par_sort_unstable_by_key(|p| p.0);
        } else {
            pairs.sort_unstable_by_key(|p| p.0);
        }
        if clash(&pairs) {
            return original(todo);
        }
    }
    todo.clear();
    todo.extend(pairs.iter().map(|p| p.1));
    true
}

fn scattered(todo: &[FormulaId]) -> bool {
    let head = &todo[..todo.len().min(65)];
    !head.windows(2).all(|w| w[0] < w[1]) && !head.windows(2).all(|w| w[0] > w[1])
}

fn list_ascending(ids: &[FormulaId], key: impl Fn(FormulaId) -> i64) -> bool {
    let Some(&first) = ids.first() else {
        return true;
    };
    let mut prev = key(first);
    let mut at = 1;
    while at < ids.len() {
        let k = key(ids[at]);
        if k <= prev {
            return false;
        }
        prev = k;
        at += 1;
    }
    true
}

fn marks_dirty_again(model: &xlcalc_model::workbook::Model, fid: FormulaId) -> bool {
    let h = model.hot(fid);
    h.member_retry || (h.spill_kept && h.legacy_array())
}

pub fn mark_dirty(wb: &mut BookMut<'_>, fid: FormulaId) {
    wb.calc.state.pre.clear();

    let mut work = std::mem::take(&mut wb.calc.state.scratch.work);
    let mut deps = std::mem::take(&mut wb.calc.state.scratch.deps);
    work.clear();
    let mut first = Some(fid);
    let mut seen_blocks = FxHashSet::default();
    while let Some(f) = first.take().or_else(|| work.pop()) {
        if f != fid
            && wb.calc.state.defer_host
            && crate::host::calls_host(wb.book(), &wb.model.formula(f).formula)
        {
            continue;
        }
        let cell = wb.model.formula(f);
        let h = wb.model.hot(f);

        if h.dirty
            && wb.calc.state.walk.tracking()
            && crate::walk::partly_clean(wb.book(), f)
            && seen_blocks.insert(f)
        {
            let (addr, spill) = (cell.addr, cell.spill);
            wb.calc.state.walk.dirtied.push(f);
            deps.clear();
            match spill {
                Some(rect) => wb
                    .calc
                    .graph
                    .dependents_of_rect(addr.sheet, &rect, &mut deps),
                None => wb
                    .calc
                    .graph
                    .dependents_of_cell(addr.sheet, addr.row, addr.col, &mut deps),
            }
            work.extend(deps.iter().copied());
            continue;
        }
        if h.dirty {
            let (retry, kept) = (h.member_retry, h.spill_kept && cell.array.is_some());
            if retry {
                wb.model.hot_mut(f).member_retry = false;
            }

            if kept {
                wb.model.hot_mut(f).spill_kept = false;
                let (addr, spill) = (wb.model.formula(f).addr, wb.model.formula(f).spill);
                deps.clear();
                match spill {
                    Some(rect) => wb
                        .calc
                        .graph
                        .dependents_of_rect(addr.sheet, &rect, &mut deps),
                    None => wb
                        .calc
                        .graph
                        .dependents_of_cell(addr.sheet, addr.row, addr.col, &mut deps),
                }
                work.extend(deps.iter().copied());
            }
            continue;
        }
        let addr = cell.addr;

        if !wb.model.data_tables.is_empty()
            && xlcalc_model::datatable::is_table_formula(&cell.formula)
        {
            crate::datatable_calc::table_cell_dirtied(wb, addr);
            continue;
        }
        let spill = cell.spill;
        wb.set_dirty(f, true);
        wb.calc.state.dirty_list.push(f);
        if wb.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic {
            wb.calc.state.entered.push(f);
            if !wb.calc.state.settled.is_empty() {
                wb.calc.state.settled.remove(&f);
            }
        }
        match spill {
            Some(rect) => {
                deps.clear();
                wb.calc
                    .graph
                    .dependents_of_rect(addr.sheet, &rect, &mut deps);
                work.extend(deps.iter().copied());
            }
            None => push_dependents(wb, f, addr, &mut deps, &mut work),
        }
    }
    wb.calc.state.scratch.work = work;
    wb.calc.state.scratch.deps = deps;
}

fn mark_volatile_at_once(wb: &mut BookMut<'_>, mut volatile: Vec<FormulaId>) -> Vec<FormulaId> {
    mark_at_once(wb, &mut volatile, true);
    volatile
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum MarkKind {
    Skip,

    Alone(bool),
    Other,
}

fn mark_at_once(wb: &mut BookMut<'_>, ids: &mut Vec<FormulaId>, volatile: bool) {
    use rayon::prelude::*;

    if volatile && fresh_plain(wb.book(), None) {
        #[cfg(debug_assertions)]
        {
            let wb_ref = wb.book();
            for &f in ids.iter() {
                let h = wb_ref.model.hot.get(f as usize);
                assert!(
                    h.is_some_and(|h| h.live && h.dirty && !marks_dirty_again(wb_ref.model, f)),
                    "a fresh list's volatile formula {f} is live, dirty and not special"
                );
            }
        }
        wb.calc.stats.vol_fresh_skipped += ids.len() as u64;

        wb.calc.state.pre.clear();
        ids.clear();
        return;
    }

    let serial = wb.model.settings.threads == 1;
    if ids.len() < PARALLEL_MIN_DIRTY
        || wb.calc.options.legacy_sched
        || wb.calc.options.no_bulk_mark
        || (serial && (!volatile || wb.calc.options.no_serial_bulk_mark))
        || wb.calc.state.walk.in_use()
    {
        return;
    }

    let ascending = ids.windows(2).all(|w| w[0] < w[1]);
    let mut sorted = std::mem::take(&mut wb.calc.state.scratch.sorted);

    let mut seen: Vec<u64> = Vec::new();
    if !ascending {
        sorted.clear();
        if serial || !wb.calc.options.no_vol_164 {
            seen = vec![0u64; wb.model.formulas.len().div_ceil(64)];
            for &f in ids.iter() {
                if let Some(w) = seen.get_mut(f as usize >> 6) {
                    *w |= 1 << (f & 63);
                } else {
                    seen.clear();
                    break;
                }
            }
            if !seen.is_empty() {
                for (w, &word) in seen.iter().enumerate() {
                    let mut b = word;
                    while b != 0 {
                        sorted.push((w as u32) << 6 | b.trailing_zeros());
                        b &= b - 1;
                    }
                }
            }
        }
        if seen.is_empty() {
            sorted.extend_from_slice(ids);
            sorted.par_sort_unstable();
            sorted.dedup();
        }
    }
    let by_id: &[FormulaId] = if ascending { ids } else { &sorted };
    let epoch = wb.calc.graph.epoch();

    let mut kinds = std::mem::take(&mut wb.calc.state.scratch.kinds);
    {
        let wb_ref = wb.book();
        let skip_position = volatile && wb_ref.calc.state.skip_position_volatile;
        let alone_ok = wb_ref.model.data_tables.is_empty();
        let cache = &wb_ref.calc.state.dep_cache.entries;
        let nowhere = CellAddr::new(SheetId(0), 0, 0);

        let classify = |deps: &mut Vec<FormulaId>, &fid: &FormulaId| {
            let Some(h) = wb_ref.model.hot.get(fid as usize).filter(|h| h.live) else {
                return (MarkKind::Other, nowhere);
            };
            let a = h.addr();
            if skip_position && volatile_by_position_only(wb_ref, fid) {
                return (MarkKind::Skip, a);
            }
            if h.dirty {
                let kind = if marks_dirty_again(wb_ref.model, fid) {
                    MarkKind::Other
                } else {
                    MarkKind::Skip
                };
                return (kind, a);
            }
            if !alone_ok || h.spills() {
                return (MarkKind::Other, a);
            }
            match cache.get(fid as usize) {
                Some(e)
                    if e.epoch == epoch
                        && (e.sheet, e.row, e.col) == (a.sheet.0, a.row, a.col)
                        && e.dep != DepEntry::MANY =>
                {
                    if e.dep == DepEntry::NONE {
                        (MarkKind::Alone(false), a)
                    } else {
                        (MarkKind::Other, a)
                    }
                }
                _ => {
                    deps.clear();
                    wb_ref
                        .calc
                        .graph
                        .dependents_of_cell(a.sheet, a.row, a.col, deps);
                    if deps.is_empty() {
                        (MarkKind::Alone(true), a)
                    } else {
                        (MarkKind::Other, a)
                    }
                }
            }
        };
        if serial {
            let mut deps = Vec::new();
            kinds.clear();
            kinds.extend(by_id.iter().map(|f| classify(&mut deps, f)));
        } else {
            by_id
                .par_iter()
                .with_min_len(1024)
                .map_init(Vec::new, classify)
                .collect_into_vec(&mut kinds);
        }
    }

    wb.calc.state.pre.clear();

    let bits = |want: fn(MarkKind) -> bool| {
        let mut b = vec![0u64; wb.model.formulas.len().div_ceil(64)];
        for (&f, k) in by_id.iter().zip(&kinds) {
            if want(k.0) {
                b[f as usize >> 6] |= 1 << (f & 63);
            }
        }
        b
    };
    let has = |b: &[u64], f: FormulaId| b[f as usize >> 6] & (1 << (f & 63)) != 0;
    let alone = |k: MarkKind| matches!(k, MarkKind::Alone(_));
    let other = kinds.iter().any(|k| k.0 == MarkKind::Other);

    let all_alone = !other && !seen.is_empty() && kinds.iter().all(|k| alone(k.0));
    let mark = if all_alone {
        std::mem::take(&mut seen)
    } else {
        bits(if other {
            |k| k == MarkKind::Skip
        } else {
            alone
        })
    };
    if other {
        ids.retain(|&f| !has(&mark, f));
    } else {
        if serial {
            for (&f, k) in by_id.iter().zip(&kinds) {
                if alone(k.0) {
                    if let Some(h) = wb.model.hot.get_mut(f as usize).filter(|h| h.live) {
                        h.dirty = true;
                    }
                }
            }
        } else {
            wb.model
                .hot
                .par_iter_mut()
                .enumerate()
                .with_min_len(4096)
                .for_each(|(i, h)| {
                    if mark[i >> 6] & (1 << (i & 63)) != 0 && h.live {
                        h.dirty = true;
                    }
                });
        }

        let st = &mut wb.calc.state;
        let at = st.dirty_list.len();
        if ascending {
            st.dirty_list.extend(
                by_id
                    .iter()
                    .zip(&kinds)
                    .filter(|(_, k)| alone(k.0))
                    .map(|(&f, _)| f),
            );
        } else {
            let mut left = mark.clone();
            st.dirty_list.extend(ids.iter().copied().filter(|&f| {
                let first = has(&left, f);
                left[f as usize >> 6] &= !(1 << (f & 63));
                first
            }));
        }
        let marked = st.dirty_list.len() - at;
        if wb.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic {
            st.entered.extend_from_slice(&st.dirty_list[at..]);
            if !st.settled.is_empty() {
                for f in &st.dirty_list[at..] {
                    st.settled.remove(f);
                }
            }
        }
        if volatile {
            wb.calc.stats.vol_marked_together += marked as u64;
        } else {
            wb.calc.stats.deps_marked_together += marked as u64;
        }

        let cache = &mut wb.calc.state.dep_cache.entries;
        for (&f, &(kind, a)) in by_id.iter().zip(&kinds) {
            if kind == MarkKind::Alone(true) {
                if cache.len() <= f as usize {
                    cache.resize(wb.model.formulas.len().max(f as usize + 1), DepEntry::EMPTY);
                }
                cache[f as usize] = DepEntry {
                    dep: DepEntry::NONE,
                    sheet: a.sheet.0,
                    row: a.row,
                    col: a.col,
                    epoch,
                };
            }
        }

        let insert = |wb: &mut BookMut<'_>, (at, col, base, bits): DirtyWord| {
            wb.model.sheets[at].dirty.insert_bits(base, col, bits);
            wb.model.sheets[at].cells.note_unclean(col);
        };

        let words_of = |sheets: &[xlcalc_model::workbook::Sheet], part: &[(MarkKind, CellAddr)]| {
            let mut words = DirtyWords::default();
            let mut out = Vec::new();
            let mut cur: Option<(SheetId, usize)> = None;
            for &(_, a) in part.iter().filter(|k| alone(k.0)) {
                let at = match cur {
                    Some((s, at)) if s == a.sheet => at,
                    _ => {
                        let Some(at) = sheets.iter().position(|s| s.id == a.sheet) else {
                            cur = None;
                            continue;
                        };
                        cur = Some((a.sheet, at));
                        at
                    }
                };
                if let Some(w) = words.add(at, a.col, a.row) {
                    out.push(w);
                }
            }
            out.append(&mut words.words);
            out
        };
        if serial || wb.calc.options.no_vol_164 {
            for w in words_of(&wb.model.sheets, &kinds) {
                insert(wb, w);
            }
        } else {
            let parts: Vec<Vec<DirtyWord>> = {
                let sheets = &wb.model.sheets[..];
                kinds
                    .par_chunks(MARK_WORDS_CHUNK)
                    .map(|part| words_of(sheets, part))
                    .collect()
            };
            for w in parts.into_iter().flatten() {
                insert(wb, w);
            }
        }
        ids.clear();
    }
    wb.calc.state.scratch.sorted = sorted;
    wb.calc.state.scratch.kinds = kinds;
}

const MARK_WORDS_CHUNK: usize = 16384;

type DirtyWord = (usize, u32, u32, u64);

#[derive(Default)]
struct DirtyWords {
    words: Vec<DirtyWord>,

    last: usize,

    evict: usize,
}

impl DirtyWords {
    const MAX: usize = 32;

    #[inline]
    fn add(&mut self, at: usize, col: u32, row: u32) -> Option<DirtyWord> {
        let (base, bit) = (row & !63, 1u64 << (row & 63));
        let k = match self.words.get(self.last) {
            Some(w) if w.0 == at && w.1 == col => Some(self.last),
            _ => self.words.iter().position(|w| w.0 == at && w.1 == col),
        };
        match k {
            Some(k) => {
                self.last = k;
                let w = &mut self.words[k];
                if w.2 == base {
                    w.3 |= bit;
                    None
                } else {
                    Some(std::mem::replace(w, (at, col, base, bit)))
                }
            }
            None if self.words.len() < Self::MAX => {
                self.last = self.words.len();
                self.words.push((at, col, base, bit));
                None
            }
            None => {
                let k = self.evict;
                self.evict = (k + 1) % Self::MAX;
                self.last = k;
                Some(std::mem::replace(&mut self.words[k], (at, col, base, bit)))
            }
        }
    }
}

pub fn mark_all_dirty(wb: &mut BookMut<'_>) -> bool {
    use rayon::prelude::*;
    wb.calc.state.fresh_plain = None;
    if !wb.model.data_tables.is_empty()
        || wb.calc.state.defer_host
        || wb.calc.state.walk.tracking()
        || !wb.calc.state.settled.is_empty()
        || wb.model.sheets.iter().any(|s| !s.dirty.is_empty())
    {
        return false;
    }

    let was_dirty = std::sync::Mutex::new(Vec::new());

    let special = std::sync::atomic::AtomicBool::new(false);
    const MARK_CHUNK: usize = 4096;
    let live: usize = wb
        .model
        .hot
        .par_chunks_mut(MARK_CHUNK)
        .enumerate()
        .map(|(k, chunk)| {
            let mut live = 0;
            for (j, h) in chunk.iter_mut().enumerate() {
                if !h.live {
                    continue;
                }
                live += 1;

                if h.member_retry || (h.spill_kept && h.legacy_array()) {
                    special.store(true, std::sync::atomic::Ordering::Relaxed);
                }
                if std::mem::replace(&mut h.dirty, true) {
                    was_dirty
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .push((k * MARK_CHUNK + j) as FormulaId);
                }
            }
            live
        })
        .sum();
    let slots = wb.model.hot.len();
    let ids: Vec<FormulaId> = if live == slots {
        (0..slots as FormulaId).collect()
    } else {
        wb.model
            .hot
            .par_iter()
            .enumerate()
            .filter(|(_, h)| h.live)
            .map(|(i, _)| i as FormulaId)
            .collect()
    };
    let mut was_dirty = was_dirty
        .into_inner()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if !was_dirty.is_empty() {
        was_dirty.sort_unstable();
        for &i in &ids {
            if was_dirty.binary_search(&i).is_err() {
                wb.model.hot[i as usize].dirty = false;
            }
        }
        return false;
    }
    if wb.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic {
        wb.calc.state.entered.extend_from_slice(&ids);
    }
    let n = ids.len();
    let list_was_empty = wb.calc.state.dirty_list.is_empty();
    if list_was_empty {
        wb.calc.state.dirty_list = ids;
    } else {
        wb.calc.state.dirty_list.extend_from_slice(&ids);
    }

    let in_stores: usize = wb
        .model
        .sheets
        .iter()
        .map(|s| s.cells.formula_count())
        .sum();
    if in_stores == n {
        for sh in wb.model.sheets.iter_mut() {
            mark_store_dirty(&sh.cells, &mut sh.dirty);
        }
    } else {
        let mut words = DirtyWords::default();
        let insert = |wb: &mut BookMut<'_>, (at, col, base, bits): DirtyWord| {
            wb.model.sheets[at].dirty.insert_bits(base, col, bits);
            wb.model.sheets[at].cells.note_unclean(col);
        };
        let mut cur: Option<(SheetId, usize)> = None;
        let list = std::mem::take(&mut wb.calc.state.dirty_list);
        for &f in &list[list.len() - n..] {
            let a = wb.model.hot(f).addr();
            let at = match cur {
                Some((s, at)) if s == a.sheet => at,
                _ => {
                    let Some(at) = wb.model.sheets.iter().position(|s| s.id == a.sheet) else {
                        cur = None;
                        continue;
                    };
                    cur = Some((a.sheet, at));
                    at
                }
            };
            if let Some(w) = words.add(at, a.col, a.row) {
                insert(wb, w);
            }
        }
        for w in std::mem::take(&mut words.words) {
            insert(wb, w);
        }
        wb.calc.state.dirty_list = list;
    }
    #[cfg(debug_assertions)]
    {
        assert_eq!(
            wb.model.sheets.iter().map(|s| s.dirty.count).sum::<usize>(),
            n,
            "the dirty index holds every marked formula once"
        );
        let list = &wb.calc.state.dirty_list;
        for &f in &list[list.len() - n..] {
            let a = wb.model.formula(f).addr;
            let mut found = false;
            if let Some(sh) = wb.model.sheet(a.sheet) {
                sh.dirty
                    .in_rect(&Rect::new(a.row, a.col, a.row, a.col), |_, _| found = true);
            }
            assert!(found, "the dirty index holds each marked formula's address");
        }
    }
    wb.calc.state.all_dirty = list_was_empty.then(|| AllDirty::now(wb.book()));
    wb.calc.state.fresh_plain = if special.into_inner() {
        None
    } else {
        wb.calc.state.all_dirty
    };
    true
}

fn mark_store_dirty(
    cells: &xlcalc_model::workbook::CellStore,
    dirty: &mut xlcalc_model::workbook::DirtyIndex,
) {
    use rayon::prelude::*;
    use xlcalc_model::workbook::{Page, BLOCK, BLOCK_BITS, PAGE_ROWS};
    const PAGE_BLOCKS: usize = (PAGE_ROWS >> BLOCK_BITS) as usize;
    let tasks: Vec<(u32, usize)> = cells
        .cols
        .iter()
        .enumerate()
        .flat_map(|(ci, c)| {
            c.blocks
                .chunks(PAGE_BLOCKS)
                .enumerate()
                .filter(|(_, bs)| bs.iter().flatten().any(|b| b.formulas > 0))
                .map(move |(p, _)| (ci as u32, p))
        })
        .collect();
    let page = |&(ci, p): &(u32, usize)| {
        let mut words = [0u64; 64];
        let blocks = &cells.cols[ci as usize].blocks;
        let end = blocks.len().min((p + 1) * PAGE_BLOCKS);
        for (k, b) in blocks[p * PAGE_BLOCKS..end].iter().enumerate() {
            let Some(b) = b.as_ref().filter(|b| b.formulas > 0) else {
                continue;
            };
            for w in 0..(BLOCK >> 6) as usize {
                words[k * (BLOCK >> 6) as usize + w] = b.formula_word(w);
            }
        }
        (ci, p, Page::from_words(words))
    };

    let pages: Vec<(u32, usize, Box<Page>)> = if tasks.len() >= 32 {
        tasks.par_iter().map(page).collect()
    } else {
        tasks.iter().map(page).collect()
    };
    let mut last_col = None;
    for (ci, p, page) in pages {
        dirty.put_page(ci, p, page);
        if last_col != Some(ci) {
            cells.note_unclean(ci);
            last_col = Some(ci);
        }
    }
}

fn fresh_plain(wb: crate::host::BookRef<'_>, taken: Option<usize>) -> bool {
    !wb.calc.options.no_fresh_marks
        && !wb.calc.options.legacy_sched
        && !wb.calc.state.walk.tracking()
        && wb.calc.state.fresh_plain.is_some_and(|a| match taken {
            None => a.holds(wb),
            Some(len) => a.holds_list(wb, len),
        })
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct AllDirty {
    len: usize,
    slots: usize,
    epoch: u64,
    stores: u64,
    pass: u32,
}

impl AllDirty {
    fn now(wb: crate::host::BookRef<'_>) -> AllDirty {
        AllDirty {
            len: wb.calc.state.dirty_list.len(),
            slots: wb.model.formulas.len(),
            epoch: wb.calc.graph.epoch(),
            stores: wb.calc.state.stores,
            pass: wb.calc.state.pass,
        }
    }

    fn holds(&self, wb: crate::host::BookRef<'_>) -> bool {
        self.holds_list(wb, wb.calc.state.dirty_list.len())
    }

    fn holds_list(&self, wb: crate::host::BookRef<'_>, len: usize) -> bool {
        let mut at_pass = AllDirty::now(wb);
        at_pass.len = len;
        at_pass.pass = at_pass.pass.wrapping_sub(1);
        *self == at_pass
    }
}

pub fn cell_changed(wb: &mut BookMut<'_>, addr: CellAddr) {
    cell_changed_with(wb, addr, None);
}

pub fn formula_written(wb: &mut BookMut<'_>, addr: CellAddr, fid: FormulaId) {
    cell_changed_with(wb, addr, Some(fid));
    mark_dirty(wb, fid);
}

fn cell_changed_with(wb: &mut BookMut<'_>, addr: CellAddr, written: Option<FormulaId>) {
    let circular_owner = wb.model.sheet(addr.sheet).and_then(|sh| {
        sh.cells.get(addr.row, addr.col)?;
        let g = sh.spills.owner_of(addr.row, addr.col)?;
        let f = wb.model.formula(g);
        (wb.calc.state.circular.contains(&g) && f.array.is_none() && f.addr != addr).then_some(g)
    });
    if circular_owner.is_some() {
        block_spill_at(wb, addr);
    }
    let mut deps = std::mem::take(&mut wb.calc.state.scratch.fanout);
    deps.clear();
    wb.calc
        .graph
        .dependents_of_cell(addr.sheet, addr.row, addr.col, &mut deps);
    if let Some(fid) = written {
        if !wb.calc.options.legacy_sched && !wb.calc.options.no_fast_write {
            let epoch = wb.calc.graph.epoch();
            let cache = &mut wb.calc.state.dep_cache;
            let i = fid as usize;
            if cache.entries.len() <= i {
                cache
                    .entries
                    .resize(wb.model.formulas.len().max(i + 1), DepEntry::EMPTY);
            }
            cache.entries[i] = DepEntry {
                dep: match deps.len() {
                    0 => DepEntry::NONE,
                    1 => deps[0],
                    _ => DepEntry::MANY,
                },
                sheet: addr.sheet.0,
                row: addr.row,
                col: addr.col,
                epoch,
            };
        }
    }
    if let Some(sh) = wb.model.sheet(addr.sheet) {
        deps.extend(sh.spills.anchors_wanting(addr.row, addr.col));
    }
    deps.retain(|&d| wb.model.formula(d).addr != addr);

    mark_at_once(wb, &mut deps, false);
    for &d in &deps {
        mark_dirty(wb, d);
    }
    wb.calc.state.scratch.fanout = deps;
}

pub fn rect_cleared(wb: &mut BookMut<'_>, sheet: SheetId, rect: Rect) {
    wb.calc.state.pre.clear();
    let mut deps = std::mem::take(&mut wb.calc.state.scratch.fanout);
    deps.clear();
    wb.calc.graph.dependents_of_rect(sheet, &rect, &mut deps);
    if let Some(sh) = wb.model.sheet(sheet) {
        deps.extend(sh.spills.anchors_wanting_rect(&rect));
    }
    mark_at_once(wb, &mut deps, false);
    for &d in &deps {
        mark_dirty(wb, d);
    }
    wb.calc.state.scratch.fanout = deps;
}

pub fn rect_changed(wb: &mut BookMut<'_>, sheet: SheetId, rect: Rect) {
    let mut deps = Vec::new();
    wb.calc.graph.dependents_of_rect(sheet, &rect, &mut deps);
    if let Some(sh) = wb.model.sheet(sheet) {
        deps.extend(sh.spills.anchors_wanting_rect(&rect));
    }
    for d in deps {
        mark_dirty(wb, d);
    }
}

pub fn name_changed(wb: &mut BookMut<'_>, key: &str) {
    name_changed_scoped(wb, key, None);
}

pub fn name_changed_keeping_this_row(
    wb: &mut BookMut<'_>,
    key: &str,
    table: (xlcalc_core::address::SheetId, xlcalc_core::address::Rect),
) {
    name_changed_scoped(wb, key, Some(table));
}

pub fn name_changed_sparing(
    wb: &mut BookMut<'_>,
    key: &str,
    spared: &rustc_hash::FxHashSet<FormulaId>,
) {
    let mut deps = Vec::new();
    wb.calc.graph.dependents_of_name(key, &mut deps);
    for fid in deps {
        wb.unlink_formula(fid);
        wb.link_formula(fid);
        if spared.contains(&fid) {
            continue;
        }
        if wb.model.hot(fid).dirty {
            wb.calc.state.dirty_list.push(fid);
        } else {
            mark_dirty(wb, fid);
        }
    }
}

fn only_this_row(f: &xlcalc_formula::formula::Formula) -> bool {
    let (mut any, mut other) = (false, false);
    xlcalc_formula::formula::walk(&f.root, &mut |n| {
        if let xlcalc_formula::formula::Node::StructRef { spec, .. } = n {
            any = true;
            other |= !spec.items.this_row;
        }
    });
    any && !other
}

fn name_changed_scoped(
    wb: &mut BookMut<'_>,
    key: &str,
    keep_this_row: Option<(xlcalc_core::address::SheetId, xlcalc_core::address::Rect)>,
) {
    let mut deps = Vec::new();
    wb.calc.graph.dependents_of_name(key, &mut deps);

    for fid in deps {
        wb.unlink_formula(fid);
        wb.link_formula(fid);
        let a = wb.model.formula(fid).addr;
        if keep_this_row.is_some_and(|(s, r)| a.sheet == s && r.contains(a.row, a.col))
            && only_this_row(&wb.model.formula(fid).formula)
        {
            continue;
        }

        if wb.model.hot(fid).dirty {
            wb.calc.state.dirty_list.push(fid);
        } else {
            mark_dirty(wb, fid);
        }
    }
}

pub fn recalc_only(wb: &mut BookMut<'_>, cells: &[CellAddr]) -> RecalcReport {
    let keep = wb.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic
        && (!wb.model.settings.multi_threaded && wb.calc.state.cmd_manual
            || !wb.calc.state.circular.is_empty()
            || !(wb.calc.state.volatile.is_empty() && wb.calc.state.host_volatile.is_empty()));
    recalc_only_with(wb, cells, keep)
}

pub fn recalc_only_with(wb: &mut BookMut<'_>, cells: &[CellAddr], keep_walk: bool) -> RecalcReport {
    let mut report = RecalcReport::default();
    wb.calc.state.pass += 1;

    let any = cells.iter().any(|&a| {
        wb.model
            .formula_at(a)
            .is_some_and(|fid| wb.model.hot(fid).dirty)
    });
    if any && !keep_walk {
        wb.calc.state.walk.invalidate();
    }
    for &a in cells {
        if let Some(fid) = wb.model.formula_at(a) {
            if wb.model.hot(fid).dirty {
                calc_root(wb, fid, &mut report);
            }
        }
    }
    if keep_walk {
        let mut walk = std::mem::take(&mut wb.calc.state.walk);
        walk.settle(|f| {
            live(wb.book(), f) && wb.calc.settle(wb.model, f) == crate::calc_state::Settle::Clean
        });
        wb.calc.state.walk = walk;
    }

    if wb.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
        wb.calc.notes.calculated(&report.sheets);
    }
    finish_report(report)
}

pub fn out_of_bound(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    wb.calc.state.bound.is_some_and(|s| {
        wb.model.formula(fid).addr.sheet != s || wb.calc.state.circular.contains(&fid)
    })
}

pub fn recalc_sheet_bounded(
    wb: &mut BookMut<'_>,
    sheet: SheetId,
    cells: &[CellAddr],
) -> RecalcReport {
    let mut report = RecalcReport::default();
    wb.calc.state.pass += 1;
    wb.calc.state.bound = Some(sheet);
    wb.calc.state.bound_stale.clear();
    for &a in cells {
        let Some(fid) = wb.model.formula_at(a) else {
            continue;
        };
        if !wb.model.hot(fid).dirty {
            continue;
        }
        if wb.calc.state.circular.contains(&fid) {
            calc_root(wb, fid, &mut report);
        } else {
            calc_root_collect(wb, fid, &mut report);
        }
    }
    wb.calc.state.bound = None;
    for fid in std::mem::take(&mut wb.calc.state.bound_stale) {
        if live(wb.book(), fid) && !wb.model.hot(fid).dirty {
            mark_dirty(wb, fid);
        }
    }
    let mut walk = std::mem::take(&mut wb.calc.state.walk);
    walk.settle(|f| {
        live(wb.book(), f) && wb.calc.settle(wb.model, f) == crate::calc_state::Settle::Clean
    });
    wb.calc.state.walk = walk;
    if wb.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
        wb.calc.notes.calculated(&report.sheets);
    }
    finish_report(report)
}

pub fn pending_formulas(wb: crate::host::BookRef<'_>) -> Vec<FormulaId> {
    let hot = &wb.model.hot;
    let mut out: Vec<(i64, FormulaId)> = wb
        .calc
        .state
        .entered
        .iter()
        .filter_map(|&g| hot.get(g as usize).filter(|h| h.live).map(|h| (h.seq, g)))
        .collect();
    out.sort_unstable();
    out.dedup();
    let fids: Vec<FormulaId> = out.into_iter().map(|(_, g)| g).collect();
    if wb.model.settings.multi_threaded {
        return fids;
    }
    let Some(pos) = crate::walk::chain_positions(wb, &fids) else {
        return fids;
    };

    let mut keyed: Vec<(Option<usize>, FormulaId)> = pos.into_iter().zip(fids).collect();
    keyed.sort_by_key(|&(p, _)| p);
    keyed.into_iter().map(|(_, g)| g).collect()
}

pub fn recalc_pending(
    wb: &mut BookMut<'_>,
    fids: &[FormulaId],
    keep_pending: bool,
) -> RecalcReport {
    let mut report = RecalcReport::default();
    wb.calc.state.pass += 1;
    if !keep_pending {
        wb.calc.state.walk.invalidate();
    }
    for &g in fids {
        if live(wb.book(), g) {
            wb.set_dirty(g, true);
            calc_root(wb, g, &mut report);
        }
    }
    if keep_pending {
        for &g in fids {
            if live(wb.book(), g) && !wb.model.hot(g).dirty {
                wb.set_dirty(g, true);
                wb.calc.state.dirty_list.push(g);
            }
        }
    }
    finish_report(report)
}

pub fn recalc(wb: &mut BookMut<'_>) -> RecalcReport {
    let tables = wb.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic
        && !wb.model.settings.except_tables;
    recalc_with(wb, tables)
}

pub fn recalc_with(wb: &mut BookMut<'_>, tables: bool) -> RecalcReport {
    recalc_with_inner(wb, tables)
}

fn recalc_with_inner(wb: &mut BookMut<'_>, tables: bool) -> RecalcReport {
    wb.calc.state.sheet_calc_pending = false;

    wb.calc.state.load_pending = None;
    wb.one_pass(|wb| {
        let mut report = recalc_cells(wb);
        if std::mem::take(&mut wb.calc.state.spill_resized) && !wb.bookkeeping() {
            let hold = !wb.calc.state.circular.is_empty() || wb.op_on(Op::HoldIter);
            let more = wb.with_op(Op::HoldIter, hold, recalc_cells);
            report.add_sheets(&more);
            report.changed.extend(more.changed);
            report.evaluations += more.evaluations;
            report.circular = report.circular.or(more.circular);
        }
        if tables && !wb.op_on(Op::HoldIter) {
            crate::datatable_calc::mark_self_fed(wb);
        }
        if tables && wb.model.data_tables.iter().any(|t| t.dirty) {
            crate::datatable_calc::table_pass(wb, &mut report);
            report = finish_report(report);
        }
        report
    })
}

pub fn snapshot_holes(wb: &mut BookMut<'_>, sheet: SheetId, fids: &[FormulaId]) {
    for &fid in fids {
        let Some(sh) = wb.model.sheet(sheet) else {
            return;
        };
        let cells = sh.spills.snapshot_cells(fid);
        if cells.is_empty() {
            continue;
        }
        let f = wb.model.formula(fid);
        let values = cells
            .into_iter()
            .map(|(r, c)| ((r, c), f.value_at(r, c)))
            .collect();
        if let Some(sh) = wb.model.sheet_mut(sheet) {
            sh.spills.set_snapshot(fid, values);
        }
    }
}

pub fn note_sheet_rows(wb: &mut BookMut<'_>) {
    for sh in wb.model.sheets.iter_mut() {
        let last = sh.cells.sticky_bounds().map(|b| b.r1);
        sh.spills.note_rows(last);
    }
}

fn names_missing_sheet(
    wb: crate::host::BookRef<'_>,
    root: &xlcalc_formula::formula::Node,
    host: SheetId,
    depth: u8,
) -> bool {
    let mut dead = false;
    let mut keys: Vec<xlcalc_core::Text> = Vec::new();
    xlcalc_formula::formula::walk(root, &mut |n| match n {
        xlcalc_formula::formula::Node::DeadRef(_) => dead = true,
        xlcalc_formula::formula::Node::Name { key, .. } => keys.push(key.clone()),
        _ => {}
    });
    xlcalc_formula::edit_geom::map_refs(root, &mut |sr, _| {
        dead |= match sr {
            xlcalc_formula::formula::SheetRef::Missing(_) => true,
            xlcalc_formula::formula::SheetRef::Sheet(id) => wb.model.sheet(*id).is_none(),
            _ => false,
        };
        None
    });
    if !dead && depth < 3 {
        for k in keys {
            if let Some(def) = wb.model.names.lookup(&k, host) {
                dead |= names_missing_sheet(wb, &def.formula.root, host, depth + 1);
            }
        }
    }
    dead
}

pub fn dead_host_formulas(wb: crate::host::BookRef<'_>) -> Vec<FormulaId> {
    if wb.calc.function_host.is_none() {
        return Vec::new();
    }
    wb.model
        .formula_ids()
        .filter(|&f| {
            let c = wb.model.formula(f);
            crate::host::calls_host(wb, &c.formula)
                && names_missing_sheet(wb, &c.formula.root, c.addr.sheet, 0)
        })
        .collect()
}

pub fn recalc_cells(wb: &mut BookMut<'_>) -> RecalcReport {
    finish_report(recalc_cells_raw(wb))
}

pub fn recalc_cells_raw(wb: &mut BookMut<'_>) -> RecalcReport {
    let _x87 = xlcalc_core::x87::Scope::enter();
    wb.flush_creation();
    note_sheet_rows(wb);
    wb.calc.state.entered.clear();
    wb.calc.state.settled.clear();
    let mut report = RecalcReport::default();
    wb.calc.state.pass += 1;
    wb.calc.state.restart_clock();
    wb.calc.state.circular_ref.clear();
    wb.calc.state.partials.clear();
    wb.calc.state.unseen.clear_late();
    wb.calc.state.circ_iterating = wb.model.settings.iteration;
    if wb.model.settings.force_full || wb.model.settings.force_full_seen {
        let all: Vec<FormulaId> = wb.model.formula_ids().collect();
        for fid in all {
            mark_dirty(wb, fid);
        }
    }
    if std::mem::take(&mut wb.calc.state.dead_pending) {
        for fid in dead_host_formulas(wb.book()) {
            mark_dirty(wb, fid);
        }
    }
    let mut volatile: Vec<FormulaId> = Vec::new();
    if !wb.calc.state.skip_volatile {
        volatile.extend(wb.calc.state.volatile.iter().copied());

        if !wb.calc.state.skip_host_volatile {
            volatile.extend(wb.calc.state.host_volatile.iter().copied());
        }
    }
    let volatile = mark_volatile_at_once(wb, volatile);
    for (k, &fid) in volatile.iter().enumerate() {
        if let Some(&n) = volatile.get(k + 8) {
            crate::calc_fast::prefetch_cell(wb.book(), n);
        }
        if wb.calc.state.skip_position_volatile && volatile_by_position_only(wb.book(), fid) {
            continue;
        }
        mark_dirty(wb, fid);
    }

    let volatile_names = if wb.calc.state.skip_volatile || wb.model.names.volatile_defs() == 0 {
        Default::default()
    } else {
        wb.model.names.index()
    };
    let mut users = Vec::new();
    for key in &volatile_names.volatile {
        users.clear();
        wb.calc.graph.dependents_of_name(key, &mut users);
        for fid in users.clone() {
            mark_dirty(wb, fid);
        }
    }

    if crate::walk::active(wb.book()) {
        crate::walk::recalc(wb, &mut report);
        wb.calc.state.dirty_list.clear();

        if wb.model.settings.iteration && !wb.op_on(Op::HoldIter) {
            let pass = wb.calc.state.pass;
            let members: Vec<FormulaId> = wb.calc.state.circular.iter().copied().collect();
            for &f in &members {
                wb.model.hot_mut(f).circular_pass = pass;
            }
            if !members.is_empty() {
                iterate(wb, members, &mut report);
            }
        }
        report.circular = wb.calc.state.circular_ref.first().copied();
        report.add_sheet_list(std::mem::take(&mut wb.calc.state.inert_sheets));
        wb.note_pass(&report.sheets);
        return report;
    }

    if wb.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
        wb.calc.state.walk.invalidate();
    }

    let circular: Vec<FormulaId> = wb.calc.state.circular.drain().collect();
    for &fid in &circular {
        if wb
            .model
            .formulas
            .get(fid as usize)
            .is_some_and(|f| f.is_some())
        {
            if wb.model.hot(fid).dirty {
                wb.calc.state.dirty_list.push(fid);
            } else {
                mark_dirty(wb, fid);
            }
        }
    }

    for fid in circular {
        let Some(f) = wb.model.formulas.get(fid as usize).and_then(|f| f.as_ref()) else {
            continue;
        };
        if let (Some(_), Some(rect)) = (&f.partial, f.spill) {
            let sheet = f.addr.sheet;
            let mut deps = Vec::new();
            wb.calc.graph.dependents_of_rect(sheet, &rect, &mut deps);
            for d in deps {
                if d != fid {
                    mark_dirty(wb, d);
                }
            }
        }
    }

    let iterative = wb.model.settings.iteration;

    let mut pool_awake = false;

    let mtr = crate::mtr::wanted(wb.book());
    if mtr {
        crate::mtr::run(wb, &mut report);
        recalc_main_after_mtr(wb, &mut report);
    } else if !iterative {
        pool_awake = parallel_phase(wb, &mut report);
        pool_awake |= crate::volpre::precompute(wb);
    } else if !wb.calc.options.no_iter_parallel {
        pool_awake = parallel_phase(wb, &mut report);
    }
    let budget = 64 * (wb.model.formulas.len() + 16) + 10_000;

    let plain_pass = !wb.calc.options.legacy_sched
        && !wb.calc.options.no_plain_root
        && !wb.calc.options.no_plain_store
        && !wb.model.precision_as_displayed();

    let forward = plain_pass && !wb.calc.options.no_forward && !wb.calc.options.no_fast_scalar;
    loop {
        let mut todo = std::mem::take(&mut wb.calc.state.dirty_list);
        let still_dirty = |&f: &FormulaId| wb.model.hot.get(f as usize).is_some_and(|h| h.dirty);

        let fresh = report.evaluations == 0 && fresh_plain(wb.book(), Some(todo.len()));
        let mut filter = false;
        let mut par = false;
        if fresh {
            debug_assert!(
                todo.iter().all(still_dirty),
                "a fresh list holds only dirty formulas"
            );
            wb.calc.stats.fresh_filters_skipped += 1;
        } else if pool_awake
            && todo.len() >= PARALLEL_MIN_DIRTY
            && wb.model.settings.threads != 1
            && !wb.calc.options.no_vol_164
            && !wb.calc.options.no_dense_sort
            && scattered(&todo)
        {
            filter = true;
            par = true;
        } else if pool_awake && todo.len() >= PARALLEL_MIN_DIRTY && wb.model.settings.threads != 1 {
            use rayon::prelude::*;
            todo = todo.into_par_iter().filter(still_dirty).collect();
        } else if todo.len() < PARALLEL_MIN_DIRTY || wb.calc.options.no_dense_sort {
            todo.retain(still_dirty);
        } else {
            filter = true;
        }
        if sort_todo(wb.book(), &mut todo, filter, par) {
            wb.calc.stats.dense_sorts += 1;
        }
        if todo.is_empty() {
            break;
        }

        let mut no_run_before = 0;

        let mut prev: Option<FormulaId> = None;
        let mut i = 0;
        let mut ahead = crate::calc_fast::PrefetchState::default();

        let prefetch = !wb.calc.state.hot_list;
        while let Some(&fid) = todo.get(i) {
            if prefetch {
                crate::calc_fast::prefetch_ahead(wb.book(), &todo, i, &mut ahead);
            }
            let h = wb.model.hot(fid);
            if !h.dirty || (h.circular_pass == wb.calc.state.pass) {
                i += 1;
                continue;
            }
            if i >= no_run_before && wb.calc.state.pre.any_live() {
                match store_precomputed_run(wb, &todo, i, &mut report, budget) {
                    Ok(end) => {
                        i = end;
                        continue;
                    }
                    Err(end) => no_run_before = end,
                }
            }
            match plain_pass.then(|| plain_root(wb, fid, prev, &mut report)) {
                Some(PlainRoot::Done) => prev = forward.then_some(fid),
                Some(PlainRoot::Lane(lane)) => {
                    prev = None;
                    calc_root_lane(wb, fid, &mut report, lane)
                }
                Some(PlainRoot::Declined) | None => {
                    prev = None;
                    calc_root_collect(wb, fid, &mut report)
                }
            }
            if report.evaluations > budget {
                break;
            }
            i += 1;
        }
        if report.evaluations > budget {
            break;
        }
    }
    wb.calc.state.pre.clear();
    apply_deferred_waits(wb);

    for fid in std::mem::take(&mut wb.calc.state.spill_dirty) {
        let keep = wb
            .model
            .hot
            .get(fid as usize)
            .is_some_and(|h| h.live && !h.dirty && h.circular_pass != wb.calc.state.pass);
        if keep {
            wb.set_dirty(fid, true);
            wb.model.hot_mut(fid).spill_kept = true;
            wb.calc.state.dirty_list.push(fid);
        }
    }

    let blocks: Vec<FormulaId> = wb.calc.state.circular.iter().copied().collect();
    for fid in blocks {
        if live(wb.book(), fid) && wb.model.formula(fid).array.is_some() {
            wb.model.hot_mut(fid).member_retry = true;
        }
    }

    let pass = wb.calc.state.pass;
    if !iterative
        && !mtr
        && wb.model.settings.multi_threaded
        && wb.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic
        && wb
            .calc
            .state
            .circular
            .iter()
            .any(|&f| live(wb.book(), f) && wb.model.hot(f).circular_pass == pass)
    {
        wb.model.settings.multi_threaded = false;
        wb.calc.state.walk.invalidate();
        crate::walk::recalc(wb, &mut report);
        wb.calc.state.dirty_list.clear();
        wb.model.settings.multi_threaded = true;
        wb.calc.state.walk.invalidate();
    }
    if iterative && !wb.op_on(Op::HoldIter) {
        let pass = wb.calc.state.pass;
        let members: Vec<FormulaId> = wb
            .calc
            .state
            .circular
            .iter()
            .copied()
            .filter(|&f| wb.model.hot(f).circular_pass == pass)
            .collect();
        if !members.is_empty() {
            iterate(wb, members, &mut report);
        }
    }
    report.circular = wb.calc.state.circular_ref.first().copied();
    if wb.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic {
        let mut walk = std::mem::take(&mut wb.calc.state.walk);
        walk.settle(|f| {
            live(wb.book(), f) && wb.calc.settle(wb.model, f) == crate::calc_state::Settle::Clean
        });
        wb.calc.state.walk = walk;
    }
    report.add_sheet_list(std::mem::take(&mut wb.calc.state.inert_sheets));
    wb.note_pass(&report.sheets);
    report
}

fn recalc_main_after_mtr(wb: &mut BookMut<'_>, report: &mut RecalcReport) {
    let pass = wb.calc.state.pass;
    let mut left: Vec<FormulaId> = wb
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
    if !left.is_empty() {
        left.sort_unstable();
        left.dedup();
        wb.model.settings.multi_threaded = false;
        wb.calc.state.walk.invalidate();
        crate::walk::recalc(wb, report);

        left.sort_by_key(|&f| wb.model.hot(f).seq);
        if let Some(pos) = crate::walk::chain_positions(wb.book(), &left) {
            let mut order: Vec<(usize, FormulaId)> = left
                .iter()
                .zip(pos)
                .filter_map(|(&f, p)| Some((p?, f)))
                .collect();
            order.sort_unstable();
            for w in order.windows(2) {
                wb.chain_after(w[1].1, w[0].1);
            }
        }
        wb.model.settings.multi_threaded = true;
        wb.calc.state.walk.invalidate();

        let members: Vec<FormulaId> = wb.calc.state.circular.iter().copied().collect();
        for f in members {
            if live(wb.book(), f) {
                wb.model.hot_mut(f).circular_pass = pass;
            }
        }
    }
    wb.calc.state.dirty_list.clear();
}

pub fn note_host_volatile(wb: &mut BookMut<'_>, fid: FormulaId, volatile: Option<bool>) {
    if volatile == Some(true) {
        wb.calc.state.host_volatile.insert(fid);
    } else if !wb.calc.state.host_volatile.is_empty() {
        wb.calc.state.host_volatile.remove(&fid);
    }
}

pub fn finish_report(mut report: RecalcReport) -> RecalcReport {
    dedup_keep_first(&mut report.changed);
    report
}

fn dedup_keep_first(list: &mut Vec<CellAddr>) {
    if list.len() < 2
        || list.windows(2).all(|w| w[0] < w[1])
        || list.windows(2).all(|w| w[0] > w[1])
    {
        return;
    }
    let mut seen = FxHashSet::with_capacity_and_hasher(list.len(), Default::default());
    list.retain(|a| seen.insert(*a));
}

const PARALLEL_MIN_DIRTY: usize = 2048;

const PARALLEL_MIN_LEVEL: usize = 256;

const MAX_PARALLEL_FANIN: usize = 64;

const HEAVY_RANGE_CELLS: u64 = 10_000;

const PARALLEL_MIN_HEAVY: usize = 16;

const PARALLEL_MIN_HEAVY_LEVEL: usize = 16;

fn heavy_formula(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    wb.model.formula(fid).precedents.iter().any(|p| match p {
        Prec::Range(s, rect) => wb
            .model
            .sheet(*s)
            .and_then(|sh| sh.cells.bounds())
            .and_then(|b| rect.intersection(&b))
            .is_some_and(|r| r.cell_count() >= HEAVY_RANGE_CELLS),
        _ => false,
    })
}

fn small_list_may_be_heavy(wb: crate::host::BookRef<'_>, pass: u32) -> bool {
    let list = &wb.calc.state.dirty_list;
    if list.len() >= PARALLEL_MIN_DIRTY {
        return true;
    }
    if !wb.model.sheets.iter().any(|s| {
        s.cells
            .bounds()
            .is_some_and(|b| b.cell_count() >= HEAVY_RANGE_CELLS)
    }) {
        return false;
    }
    list.iter()
        .filter(|&&f| {
            wb.model
                .hot
                .get(f as usize)
                .is_some_and(|h| h.dirty && h.circular_pass != pass)
                && heavy_formula(wb, f)
        })
        .take(PARALLEL_MIN_HEAVY)
        .count()
        >= PARALLEL_MIN_HEAVY
}

type Evaluated = (u32, Value, bool, bool, bool, Option<bool>);

struct EdgeChunk {
    edges: Vec<(u32, u32)>,
    deg: Vec<u32>,
    seqs: Vec<i64>,
    waits: bool,
    wide: Vec<u32>,

    loose: Vec<u32>,
}

const GATE_SAMPLES: usize = 2048;

fn sample_has_ready(wb: crate::host::BookRef<'_>, pass: u32) -> bool {
    let list = &wb.calc.state.dirty_list;
    let n = list.len();
    if n < 2 * GATE_SAMPLES.max(PARALLEL_MIN_DIRTY) {
        return true;
    }
    let step = n / GATE_SAMPLES;
    let mut probe = Vec::new();
    (0..GATE_SAMPLES).any(|k| {
        let f = list[k * step + step / 2];
        let Some(Some(c)) = wb.model.formulas.get(f as usize) else {
            return false;
        };
        let h = wb.model.hot(f);
        if !h.dirty || h.circular_pass == pass || c.formula.volatile {
            return false;
        }
        probe.clear();
        dirty_precedents_limited(wb, f, &mut probe, 0);
        probe.is_empty()
    })
}

fn parallel_phase(wb: &mut BookMut<'_>, report: &mut RecalcReport) -> bool {
    use rayon::prelude::*;
    if wb.model.settings.threads == 1 {
        return false;
    }
    let pass = wb.calc.state.pass;
    let fresh = wb
        .calc
        .state
        .all_dirty
        .take()
        .is_some_and(|a| a.holds(wb.book()));
    if wb.calc.state.dirty_list.len() < PARALLEL_MIN_HEAVY {
        return false;
    }
    if !small_list_may_be_heavy(wb.book(), pass) {
        #[cfg(debug_assertions)]
        {
            let wb_ref = wb.book();
            let mut d: Vec<FormulaId> = wb_ref
                .calc
                .state
                .dirty_list
                .iter()
                .copied()
                .filter(|&f| {
                    wb_ref
                        .model
                        .hot
                        .get(f as usize)
                        .is_some_and(|h| h.dirty && h.circular_pass != pass)
                })
                .collect();
            d.sort_unstable();
            d.dedup();
            let heavy = d.iter().filter(|&&f| heavy_formula(wb_ref, f)).count();
            assert!(
                d.len() < PARALLEL_MIN_DIRTY
                    && (d.len() < PARALLEL_MIN_HEAVY || heavy < PARALLEL_MIN_HEAVY),
                "the early decline is the collected set's decision"
            );
        }
        return false;
    }
    if !wb.calc.options.legacy_sched && !sample_has_ready(wb.book(), pass) {
        return false;
    }
    let dirty_list_len = wb.calc.state.dirty_list.len();
    let mut slow_store = false;

    let mut unstored: Vec<u32> = Vec::new();
    let mut dirty: Vec<FormulaId> = if fresh {
        #[cfg(debug_assertions)]
        {
            let list = &wb.calc.state.dirty_list;
            assert!(list.is_sorted_by(|a, b| a < b));
            assert!(list.iter().all(|&f| {
                wb.model
                    .hot
                    .get(f as usize)
                    .is_some_and(|h| h.dirty && h.circular_pass != pass)
            }));
            assert_eq!(list.len(), wb.model.hot.iter().filter(|h| h.live).count());
        }
        wb.calc.state.dirty_list.clone()
    } else {
        let wb_ref = wb.book();
        let live = |&f: &FormulaId| {
            wb_ref
                .model
                .hot
                .get(f as usize)
                .is_some_and(|h| h.dirty && h.circular_pass != pass)
        };
        if wb_ref.calc.state.dirty_list.len() >= PARALLEL_MIN_DIRTY {
            wb_ref
                .calc
                .state
                .dirty_list
                .par_iter()
                .copied()
                .filter(live)
                .collect()
        } else {
            wb_ref
                .calc
                .state
                .dirty_list
                .iter()
                .copied()
                .filter(live)
                .collect()
        }
    };

    if dirty.len() < PARALLEL_MIN_HEAVY {
        return false;
    }
    if !dirty.is_sorted() {
        dirty.par_sort_unstable();
    }
    dirty.dedup();

    let small = dirty.len() < PARALLEL_MIN_DIRTY;
    let min_level = if dirty.len() >= PARALLEL_MIN_DIRTY {
        PARALLEL_MIN_LEVEL
    } else {
        let wb_ref = wb.book();
        let heavy = dirty
            .iter()
            .filter(|&&f| heavy_formula(wb_ref, f))
            .take(PARALLEL_MIN_HEAVY)
            .count();
        if heavy < PARALLEL_MIN_HEAVY {
            return false;
        }
        PARALLEL_MIN_HEAVY_LEVEL
    };

    let ns = names_static(wb);
    let fuse = !wb.calc.options.no_fused_store && !small;

    let mut volatile_users: FxHashSet<FormulaId> = FxHashSet::default();
    let mut users = Vec::new();

    let walk_names = if wb.model.names.volatile_defs() > 0 {
        usize::MAX
    } else {
        0
    };
    for d in wb
        .model
        .names
        .iter()
        .take(walk_names)
        .filter(|d| d.formula.volatile)
    {
        users.clear();
        wb.calc
            .graph
            .dependents_of_name(&xlcalc_core::text::name_key(&d.name), &mut users);
        volatile_users.extend(users.iter().copied());
    }

    let Some(late) = late_marked(wb.book(), &dirty, &volatile_users) else {
        return true;
    };

    let key = (fresh && !wb.calc.options.no_level_cache && late.is_empty())
        .then(|| level_key(wb.book()))
        .flatten();
    let cached = match &key {
        Some(k) => wb
            .calc
            .state
            .level_cache
            .take()
            .filter(|c| c.key == *k && c.dirty == dirty && c.volatile_users == volatile_users),
        None => None,
    };

    let start_at = match cached {
        Some(mut c) => {
            wb.calc.stats.level_cache_hits += 1;

            if c.graph.loose_names != names_stamp(wb.book()) {
                c.graph.loose = loose_of(wb.book(), &dirty, &volatile_users, ns);
                c.graph.loose_names = names_stamp(wb.book());
            }
            #[cfg(debug_assertions)]
            {
                let index_of = index_in(wb.book(), &dirty);
                let g = level_graph(wb.book(), &dirty, &index_of, &volatile_users, ns);

                let g = crate::calc_state::LevelGraph { waits: None, ..g };
                let kept = crate::calc_state::LevelGraph {
                    waits: None,
                    ..c.graph.clone()
                };
                assert!(g == kept, "the kept levels are this recalculation's");
            }
            let mut early =
                EarlyAggregates::new(wb.book(), &c.graph, &c.rest, &dirty, &volatile_users);
            let fused = fuse.then_some(&c.graph.loose[..]);
            match cached_levels(wb, &dirty, &c.levels, min_level, fused, report, &mut early) {
                None => {
                    let list_unchanged = wb.calc.state.dirty_list.len() == dirty_list_len;
                    let index_of = if list_unchanged {
                        Vec::new()
                    } else {
                        index_in(wb.book(), &dirty)
                    };
                    let candidates = list_unchanged.then(|| c.rest.clone());
                    let early = if list_unchanged {
                        early.results
                    } else {
                        Vec::new()
                    };
                    let all_stored = heavy_leftovers(
                        wb,
                        &dirty,
                        &index_of,
                        &volatile_users,
                        report,
                        candidates,
                        early,
                    );
                    if all_stored
                        && list_unchanged
                        && wb.calc.state.dirty_list.len() == dirty_list_len
                    {
                        wb.calc.state.dirty_list.clear();
                    }

                    let mut c = c;
                    if let Some(order) = c.graph.waits.take() {
                        let crate::calc_state::LevelCache {
                            key,
                            graph,
                            levels,
                            rest,
                            replays,
                            ..
                        } = &mut *c;
                        let indeg = &graph.indeg;
                        let in_level = |i: u32| indeg[i as usize] != u32::MAX;

                        let stored = |i: u32| rest.binary_search(&i).is_err();
                        match replay_waits(
                            wb,
                            &dirty,
                            &mut graph.seqs,
                            &order,
                            &in_level,
                            &stored,
                            Some((rest, replays)),
                        ) {
                            None => return true,
                            Some(r) => {
                                if r == Replayed::Relaid {
                                    resort_levels(levels, &graph.seqs);
                                }
                                key.topo = wb.calc.state.topo;
                                graph.waits = Some(order);
                            }
                        }
                    }
                    wb.calc.state.level_cache = Some(c);
                    return true;
                }
                Some((k, resume)) => {
                    let c = *c;
                    let mut g = c.graph;
                    let mut ignored = Vec::new();
                    for level in &c.levels[..k] {
                        for &i in level {
                            release_readers(&mut g, i, &mut ignored);
                            ignored.clear();
                        }
                    }
                    let index_of = index_in(wb.book(), &dirty);
                    match resume {
                        Resume::Results(results) => {
                            let level = c.levels.into_iter().nth(k).unwrap_or_default();
                            (index_of, g, level, Some(results), early, true)
                        }
                        Resume::Stored(left) => {
                            let mut skip = left.clone();
                            skip.sort_unstable();
                            let mut next = Vec::new();
                            for &i in &c.levels[k] {
                                if skip.binary_search(&i).is_err() {
                                    release_readers(&mut g, i, &mut next);
                                }
                            }
                            unstored.extend(left);
                            (index_of, g, next, None, early, true)
                        }
                    }
                }
            }
        }
        None => {
            let enough_ready = {
                let wb_ref = wb.book();
                let volatile_users = &volatile_users;
                dirty
                    .par_iter()
                    .map_init(Vec::new, |probe, &f| {
                        if wb_ref.model.formula(f).formula.volatile || volatile_users.contains(&f) {
                            return false;
                        }
                        probe.clear();
                        dirty_precedents_limited(wb_ref, f, probe, 0);
                        probe.is_empty()
                    })
                    .filter(|&r| r)
                    .take_any(min_level)
                    .count()
                    >= min_level
            };
            if !enough_ready {
                return true;
            }
            let index_of = index_in(wb.book(), &dirty);
            let mut g = level_graph(wb.book(), &dirty, &index_of, &volatile_users, ns);
            for &f in &late {
                if let Some(&i) = index_of.get(f as usize).filter(|&&i| i != u32::MAX) {
                    g.indeg[i as usize] = u32::MAX;
                }
            }
            let n = dirty.len();

            let level: Vec<u32> = (0..n as u32)
                .filter(|&i| g.indeg[i as usize] == 0)
                .collect();
            if level.len() < min_level || (small && level.len() != n) {
                return true;
            }

            let left: Vec<u32> = (0..n as u32)
                .into_par_iter()
                .filter(|&i| g.indeg[i as usize] == u32::MAX)
                .take_any(EARLY_MAX + 1)
                .collect();
            let early = EarlyAggregates::new(wb.book(), &g, &left, &dirty, &volatile_users);
            (index_of, g, level, None, early, false)
        }
    };
    let (index_of, mut g, mut level, mut pending, mut early, resumed) = start_at;

    let keep = key.filter(|_| !resumed);

    let built_indeg = keep.as_ref().map(|_| g.indeg.clone());

    let loose = std::mem::take(&mut g.loose);
    let mut kept_levels: Vec<Vec<u32>> = Vec::new();
    let n = dirty.len();
    while !level.is_empty() {
        if slow_store {
            sort_by_key_exact(&mut level, |i| wb.model.hot(dirty[i as usize]).seq);
        } else {
            debug_assert!(level
                .iter()
                .all(|&i| g.seqs[i as usize] == wb.model.hot(dirty[i as usize]).seq));
            sort_by_key_exact(&mut level, |i| g.seqs[i as usize]);
        }
        if keep.is_some() {
            kept_levels.push(level.clone());
        }
        let mut next = Vec::new();
        let results = match pending.take() {
            Some(results) => results,
            None => {
                let no_waits = wb.calc.options.no_chain_waits;
                let wide = !no_waits && g.waits.as_ref().is_some_and(|o| !o.wide_todo.is_empty());

                let fused = fuse && !wide && fusable(wb.book(), level.len(), min_level, &early);
                let undone = match fused {
                    true => match fused_level(wb, &dirty, &level, &loose, report, |i| {
                        release_readers(&mut g, i, &mut next)
                    }) {
                        Fused::Stored(left) => {
                            unstored.extend(left);
                            early.after_store(wb.book(), &dirty);
                            level = next;
                            continue;
                        }
                        Fused::Undone(results) => Some(results),
                    },
                    false => None,
                };
                let todo = g
                    .waits
                    .as_deref_mut()
                    .filter(|o| !no_waits && !o.wide_todo.is_empty());
                let book = wb.book();
                let ((results, stats), waits) = match (undone, todo) {
                    (Some(results), _) => ((results, CalcStats::default()), None),
                    (None, Some(order)) => rayon::join(
                        || eval_level_with(book, &dirty, &level, min_level, &mut early),
                        || Some(resolve_wide(book, &dirty, &index_of, order)),
                    ),
                    (None, None) => (
                        eval_level_with(book, &dirty, &level, min_level, &mut early),
                        None,
                    ),
                };
                if waits == Some(false) {
                    g.waits = None;
                }
                wb.calc.stats.add(&stats);
                results
            }
        };
        if small && !(results.iter().all(|r| r.2) && plain_results(wb.book(), &results)) {
            return true;
        }
        if plain_results(wb.book(), &results) {
            unstored.extend(fast_store(wb, &dirty, results, report, |i| {
                release_readers(&mut g, i, &mut next)
            }));
            early.after_store(wb.book(), &dirty);
            level = next;
            continue;
        }
        slow_store = true;

        early = EarlyAggregates::default();

        let mut stale: FxHashSet<FormulaId> = FxHashSet::default();
        for (i, v, ok, spill, _, same) in results {
            let fid = dirty[i as usize];
            report.evaluated(wb.model.formula(fid).addr.sheet);
            if !ok || stale.contains(&fid) {
                continue;
            }
            let (sheet, old_spill) = {
                let f = wb.model.formula(fid);
                (f.addr.sheet, f.spill)
            };
            wb.calc.state.read_spill = spill;
            wb.calc.state.same_hint = same;
            store_result(wb, fid, v, report);
            let new_spill = wb.model.formula(fid).spill;
            if old_spill != new_spill {
                let mut deps = Vec::new();
                for r in [old_spill, new_spill].into_iter().flatten() {
                    wb.calc.graph.dependents_of_rect(sheet, &r, &mut deps);
                }
                stale.extend(deps);
            }
            release_readers(&mut g, i, &mut next);
        }
        level = next;
    }
    g.loose = loose;
    let list_unchanged = !slow_store && wb.calc.state.dirty_list.len() == dirty_list_len;

    let candidates = list_unchanged.then(|| {
        use rayon::prelude::*;
        let mut c: Vec<u32> = (0..n as u32)
            .into_par_iter()
            .filter(|&i| g.indeg[i as usize] != 0)
            .collect();
        c.extend(unstored.iter().copied());
        c.par_sort_unstable();
        c.dedup();
        c
    });

    let kept = match (keep, built_indeg, &candidates) {
        (Some(key), Some(indeg), Some(rest)) if unstored.is_empty() => {
            Some((key, indeg, rest.clone()))
        }
        _ => None,
    };
    let early = if candidates.is_some() {
        early.results
    } else {
        Vec::new()
    };
    let all_stored = heavy_leftovers(
        wb,
        &dirty,
        &index_of,
        &volatile_users,
        report,
        candidates,
        early,
    );

    let mut kept = kept;
    let mut kept_seqs = None;
    let mut replays = Replays::default();
    let no_waits = wb.calc.options.no_chain_waits;
    if let Some(order) = g
        .waits
        .as_deref_mut()
        .filter(|o| !no_waits && !o.wide_todo.is_empty())
    {
        if !resolve_wide(wb.book(), &dirty, &index_of, order) {
            g.waits = None;
        }
    }
    if let Some(order) = g.waits.take().filter(|_| !wb.calc.options.no_chain_waits) {
        let indeg = kept.as_ref().map(|k| k.1.clone());
        let in_level = |i: u32| indeg.as_ref().is_some_and(|d| d[i as usize] != u32::MAX);
        let rest = kept.as_ref().map(|k| k.2.clone());
        let memo = rest.as_deref().map(|r| (r, &mut replays));

        let all_ready_stored = list_unchanged && unstored.is_empty();
        let indeg = &g.indeg;
        let stored = |i: u32| all_ready_stored && indeg[i as usize] == 0;
        match replay_waits(wb, &dirty, &mut g.seqs, &order, &in_level, &stored, memo) {
            None => kept = None,
            Some(r) => {
                if r == Replayed::Relaid {
                    resort_levels(&mut kept_levels, &g.seqs);
                }
                kept_seqs = Some(order);
            }
        }
    }

    if fresh && all_stored && list_unchanged && wb.calc.state.dirty_list.len() == dirty_list_len {
        wb.calc.state.dirty_list.clear();
    }
    if let Some((mut key, indeg, rest)) = kept {
        if let Some(order) = kept_seqs {
            key.topo = wb.calc.state.topo;
            g.waits = Some(order);
        }
        wb.calc.state.level_cache = Some(Box::new(crate::calc_state::LevelCache {
            key,
            dirty,
            volatile_users,
            graph: crate::calc_state::LevelGraph { indeg, ..g },
            levels: kept_levels,
            rest,
            replays,
        }));
    }
    true
}

fn late_marked(
    wb: crate::host::BookRef<'_>,
    dirty: &[FormulaId],
    volatile_users: &FxHashSet<FormulaId>,
) -> Option<Vec<FormulaId>> {
    use rayon::prelude::*;
    if !wb.model.settings.multi_threaded || wb.calc.function_host.is_none() {
        return Some(Vec::new());
    }
    let callers: Vec<FormulaId> = dirty
        .par_iter()
        .copied()
        .filter(|&f| crate::host::calls_host_with_reference(wb, &wb.model.formula(f).formula))
        .collect();
    let opaque = |f: FormulaId| {
        let c = wb.model.formula(f);
        c.formula.volatile
            || volatile_users.contains(&f)
            || !reads_static_only(wb, &c.formula.root, c.addr.sheet, 0)
    };
    let mut read = Vec::new();
    for &u in &callers {
        if opaque(u) {
            return None;
        }
        dirty_precedents(wb, u, &mut read);
    }
    read.sort_unstable();
    read.dedup();
    let mut late = read.clone();
    for &s in &read {
        if opaque(s) {
            return None;
        }
        dirty_precedents(wb, s, &mut late);
    }
    late.sort_unstable();
    late.dedup();
    Some(late)
}

fn reads_static_only(
    wb: crate::host::BookRef<'_>,
    node: &Node,
    sheet: SheetId,
    depth: usize,
) -> bool {
    if depth > 8 {
        return false;
    }
    let mut ok = true;
    xlcalc_formula::formula::walk(node, &mut |n| {
        ok = ok
            && match n {
                Node::Spill(_) | Node::Call { .. } | Node::Lambda(_) | Node::Binary(..) => {
                    static_node(n)
                }
                Node::Name { key, sheet: at, .. } => {
                    let def = match at {
                        Some(SheetRef::Sheet(id)) => wb
                            .model
                            .names
                            .get(key, Some(*id))
                            .or_else(|| wb.model.names.get(key, None)),
                        Some(_) => None,
                        None => wb.model.names.lookup(key, sheet),
                    };
                    def.is_none_or(|d| reads_static_only(wb, &d.formula.root, sheet, depth + 1))
                }
                Node::NamedCall { key, .. } => {
                    wb.function_host()
                        .is_some_and(|h| h.signature(key).is_some())
                        || wb.model.names.lookup(key, sheet).is_none()
                }
                _ => true,
            };
    });
    ok
}

fn static_node(n: &Node) -> bool {
    use xlcalc_parser::ast::BinOp;
    match n {
        Node::Spill(_) | Node::Call { .. } | Node::Lambda(_) => false,
        Node::Binary(BinOp::Range, a, b) => {
            matches!(
                (a.unwrap_ws(), b.unwrap_ws()),
                (Node::Ref(..), Node::Ref(..))
            )
        }
        _ => true,
    }
}

pub(crate) fn tree_reads_static(root: &Node) -> bool {
    let mut ok = true;
    xlcalc_formula::formula::walk(root, &mut |n| ok = ok && static_node(n));
    ok
}

fn level_key(wb: crate::host::BookRef<'_>) -> Option<crate::calc_state::LevelKey> {
    if wb.calc.state.bound.is_some() || wb.model.sheets.iter().any(|s| !s.spills.is_empty()) {
        return None;
    }
    Some(crate::calc_state::LevelKey {
        epoch: wb.calc.graph.epoch(),
        topo: wb.calc.state.topo,
        slots: wb.model.formulas.len(),
        volatile_defs: wb.model.names.volatile_defs(),
        volatile: wb.calc.state.volatile.len(),
        threads: wb.model.settings.threads,
        multi_threaded: wb.model.settings.multi_threaded,
        sheets: wb.model.sheets.iter().map(|s| s.id).collect(),
    })
}

fn index_in(wb: crate::host::BookRef<'_>, dirty: &[FormulaId]) -> Vec<u32> {
    let mut index_of = vec![u32::MAX; wb.model.formulas.len()];
    for (i, &f) in dirty.iter().enumerate() {
        index_of[f as usize] = i as u32;
    }
    index_of
}

fn level_graph(
    wb_ref: crate::host::BookRef<'_>,
    dirty: &[FormulaId],
    index_of: &[u32],
    volatile_users: &FxHashSet<FormulaId>,
    names_static: bool,
) -> crate::calc_state::LevelGraph {
    use rayon::prelude::*;
    let n = dirty.len();

    const CHUNK: usize = 2048;
    let parts: Vec<EdgeChunk> = dirty
        .par_chunks(CHUNK)
        .enumerate()
        .map(|(ci, fs)| {
            let mut c = EdgeChunk {
                edges: Vec::new(),
                deg: Vec::with_capacity(fs.len()),
                seqs: Vec::with_capacity(fs.len()),
                waits: false,
                wide: Vec::new(),
                loose: Vec::new(),
            };
            let mut pre = Vec::new();
            for (k, &f) in fs.iter().enumerate() {
                let i = (ci * CHUNK + k) as u32;

                let own = wb_ref.model.hot(f).seq;
                c.seqs.push(own);
                if wb_ref.model.formula(f).formula.volatile || volatile_users.contains(&f) {
                    c.deg.push(u32::MAX);
                    continue;
                }
                if !fused_static(wb_ref, f, names_static) {
                    c.loose.push(i);
                }
                pre.clear();
                dirty_precedents_limited(wb_ref, f, &mut pre, MAX_PARALLEL_FANIN);

                dedup_keep_last(&mut pre);
                if pre.len() > MAX_PARALLEL_FANIN {
                    c.wide.push(i);
                    c.deg.push(u32::MAX);
                    continue;
                }
                let mut d = 0;
                for &p in &pre {
                    let j = index_of[p as usize];
                    if j != u32::MAX {
                        c.edges.push((j, i));
                        d += 1;
                    }
                }

                c.waits = c.waits || pre.iter().any(|&p| wb_ref.model.hot(p).seq > own);
                c.deg.push(d);
            }
            c
        })
        .collect();
    let mut indeg: Vec<u32> = Vec::with_capacity(n);
    let mut edges: Vec<(u32, u32)> = Vec::with_capacity(parts.iter().map(|p| p.edges.len()).sum());

    let mut seqs: Vec<i64> = Vec::with_capacity(n);
    let waits = parts.iter().any(|p| p.waits);

    let wide_todo: Vec<u32> = parts.iter().flat_map(|p| p.wide.iter().copied()).collect();
    let loose: Vec<u32> = parts.iter().flat_map(|p| p.loose.iter().copied()).collect();
    for p in parts {
        edges.extend(p.edges);
        indeg.extend(p.deg);
        seqs.extend(p.seqs);
    }

    let mut start = vec![0u32; n + 1];
    for &(j, _) in &edges {
        start[j as usize + 1] += 1;
    }
    for k in 0..n {
        start[k + 1] += start[k];
    }
    let mut fill = start.clone();
    let mut readers = vec![0u32; edges.len()];
    for &(j, i) in &edges {
        readers[fill[j as usize] as usize] = i;
        fill[j as usize] += 1;
    }
    crate::calc_state::LevelGraph {
        indeg,
        start,
        readers,
        seqs,
        waits: (waits || !wide_todo.is_empty()).then(|| {
            Box::new(crate::calc_state::WaitOrder::new(
                n, edges, wide_todo, waits,
            ))
        }),
        loose,
        loose_names: names_stamp(wb_ref),
    }
}

fn names_stamp(wb: crate::host::BookRef<'_>) -> (usize, u64) {
    let names = &wb.model.names;
    (names as *const _ as usize, names.epoch())
}

fn loose_of(
    wb: crate::host::BookRef<'_>,
    dirty: &[FormulaId],
    volatile_users: &FxHashSet<FormulaId>,
    names_static: bool,
) -> Vec<u32> {
    use rayon::prelude::*;
    (0..dirty.len() as u32)
        .into_par_iter()
        .filter(|&i| {
            let f = dirty[i as usize];
            !(wb.model.formula(f).formula.volatile
                || volatile_users.contains(&f)
                || fused_static(wb, f, names_static))
        })
        .collect()
}

fn resolve_wide(
    wb_ref: crate::host::BookRef<'_>,
    dirty: &[FormulaId],
    index_of: &[u32],
    order: &mut crate::calc_state::WaitOrder,
) -> bool {
    use rayon::prelude::*;
    let n = dirty.len();
    let todo = std::mem::take(&mut order.wide_todo);
    order.wide = todo
        .par_iter()
        .map_init(Vec::new, |pre, &i| {
            let f = dirty[i as usize];
            let own = wb_ref.model.hot(f).seq;
            pre.clear();
            dirty_precedents_par(wb_ref, f, pre);
            #[cfg(debug_assertions)]
            {
                let mut one = Vec::new();
                dirty_precedents(wb_ref, f, &mut one);
                assert!(*pre == one, "the walk on all threads is the walk");
            }
            if !pre.iter().any(|&p| wb_ref.model.hot(p).seq > own) {
                return None;
            }

            let mut seen = vec![0u64; n.div_ceil(64)];
            let mut all: Vec<u32> = pre
                .iter()
                .rev()
                .map(|&p| index_of[p as usize])
                .filter(|&j| {
                    if j == u32::MAX {
                        return false;
                    }
                    let (w, bit) = (j as usize / 64, 1u64 << (j % 64));
                    let new = seen[w] & bit == 0;
                    seen[w] |= bit;
                    new
                })
                .collect();
            all.reverse();
            Some((i, all))
        })
        .flatten()
        .collect();
    order.edge_waits || !order.wide.is_empty()
}

fn dedup_keep_last(v: &mut Vec<FormulaId>) {
    if v.len() < 2 {
        return;
    }
    if v.len() <= 16 {
        let mut k = 0;
        for i in 0..v.len() {
            if !v[i + 1..].contains(&v[i]) {
                v[k] = v[i];
                k += 1;
            }
        }
        v.truncate(k);
        return;
    }
    let mut seen = FxHashSet::with_capacity_and_hasher(v.len(), Default::default());
    let mut keep: Vec<FormulaId> = v
        .iter()
        .rev()
        .copied()
        .filter(|&p| seen.insert(p))
        .collect();
    keep.reverse();
    *v = keep;
}

const PAR_PEND: usize = 4096;

fn scan_waits(
    wb: crate::host::BookRef<'_>,
    dirty: &[FormulaId],
    seqs: &[i64],
    order: &crate::calc_state::WaitOrder,
    stored: &(dyn Fn(u32) -> bool + Sync),
) -> Vec<(u32, u32, bool)> {
    use rayon::prelude::*;
    let left = |i: u32| !stored(i) && wb.model.hot(dirty[i as usize]).dirty;
    let n = dirty.len();

    let done_at_start = |i: u32| {
        left(i) && {
            let mut p = order.precedents(i).peekable();
            p.peek().is_none() || p.any(left)
        }
    };

    let mut state = vec![0u8; n];
    let done = |state: &mut [u8], i: u32| {
        let s = &mut state[i as usize];
        if *s == 0 {
            *s = if done_at_start(i) { 2 } else { 1 };
        }
        *s == 2
    };

    let open_now = |state: &[u8], j: u32, at_root: i64| {
        seqs[j as usize] > at_root
            && match state[j as usize] {
                0 => !done_at_start(j),
                s => s == 1,
            }
    };

    let mut roots: Vec<u32> = (0..n as u32)
        .into_par_iter()
        .filter(|&i| {
            let own = seqs[i as usize];
            order.precedents(i).any(|j| seqs[j as usize] > own) && !done_at_start(i)
        })
        .collect();
    sort_by_key_exact(&mut roots, |i| seqs[i as usize]);
    let mut on_stack = vec![false; n];
    let mut waited: Vec<u32> = vec![u32::MAX; n];
    let mut out = Vec::new();
    let mut stack: Vec<(u32, bool)> = Vec::new();
    let mut pend: Vec<u32> = Vec::new();
    for root in roots {
        if done(&mut state, root) {
            continue;
        }
        let at_root = seqs[root as usize];

        let open = |state: &mut [u8], j: u32| seqs[j as usize] > at_root && !done(state, j);
        stack.push((root, false));
        on_stack[root as usize] = true;
        while let Some(&(top, prechecked)) = stack.last() {
            let t = top as usize;
            if state[t] == 2 {
                on_stack[t] = false;
                stack.pop();
                continue;
            }

            let mut met_all = false;
            if !prechecked {
                stack.last_mut().unwrap().1 = true;
                pend.clear();

                let wide = order.wide_precedents(top);
                if wide.len() >= PAR_PEND {
                    let st = &state;
                    let edges = order.edge_precedents(top);
                    pend.extend(edges.filter(|&j| open_now(st, j, at_root)));
                    pend.par_extend(
                        wide.par_iter()
                            .copied()
                            .filter(|&j| open_now(st, j, at_root)),
                    );
                } else {
                    pend.extend(order.precedents(top).filter(|&j| open(&mut state, j)));
                }

                if !pend.is_empty()
                    && !crate::host::calls_host(wb, &wb.model.formula(dirty[t]).formula)
                {
                    if let Some(&last) = pend.last() {
                        waited[t] = last;

                        let mut k = 0;
                        met_all = true;

                        if pend.len() >= PAR_PEND {
                            let st = &state;
                            let on = &on_stack;
                            let ready = pend
                                .par_iter()
                                .position_first(|&j| {
                                    !on[j as usize]
                                        && order.precedents(j).any(|p| open_now(st, p, at_root))
                                })
                                .unwrap_or(pend.len());
                            for &j in &pend[..ready] {
                                if on_stack[j as usize] {
                                    met_all = false;
                                } else {
                                    state[j as usize] = 2;
                                }
                            }
                            k = ready;
                        }
                        while let Some(&j) = pend.get(k) {
                            if on_stack[j as usize] {
                                met_all = false;
                            } else {
                                if order.precedents(j).any(|p| open(&mut state, p)) {
                                    break;
                                }
                                state[j as usize] = 2;
                            }
                            k += 1;
                        }

                        if k < pend.len() {
                            for &j in pend[k..].iter().rev() {
                                if !on_stack[j as usize] {
                                    on_stack[j as usize] = true;
                                    stack.push((j, false));
                                }
                            }
                            continue;
                        }
                    }
                }
            }

            let first = if met_all {
                None
            } else {
                order.precedents(top).find(|&j| open(&mut state, j))
            };
            if let Some(j) = first {
                waited[t] = j;
                if on_stack[j as usize] {
                    let k = stack.iter().rposition(|s| s.0 == j).unwrap();
                    let e = stack.remove(k);
                    stack.push(e);
                } else {
                    on_stack[j as usize] = true;
                    stack.push((j, false));
                }
                continue;
            }
            state[t] = 2;
            on_stack[t] = false;
            stack.pop();
            if waited[t] != u32::MAX {
                out.push((top, waited[t], left(top)));
            }
        }
    }
    out
}

type Replay = (Vec<u64>, Vec<bool>, Vec<(u32, u32, bool)>);

#[derive(Default, Debug)]
pub struct Replays {
    level_keys: Option<Vec<i64>>,
    kept: Vec<Replay>,
}

impl Replays {
    fn places(
        &mut self,
        rest: &[u32],
        seqs: &[i64],
        in_level: &(dyn Fn(u32) -> bool + Sync),
    ) -> Vec<u64> {
        use rayon::prelude::*;
        let keys: Vec<i64> = rest.iter().map(|&i| seqs[i as usize]).collect();

        let before: Vec<u64> = if keys.len() <= 8 {
            (0..seqs.len() as u32)
                .into_par_iter()
                .filter(|&i| in_level(i))
                .fold(
                    || vec![0u64; keys.len()],
                    |mut c, i| {
                        let s = seqs[i as usize];
                        for (n, &k) in c.iter_mut().zip(&keys) {
                            *n += u64::from(s < k);
                        }
                        c
                    },
                )
                .reduce(
                    || vec![0u64; keys.len()],
                    |mut a, b| {
                        for (x, y) in a.iter_mut().zip(b) {
                            *x += y;
                        }
                        a
                    },
                )
        } else {
            let level_keys = self.level_keys.get_or_insert_with(|| {
                let mut k: Vec<i64> = (0..seqs.len() as u32)
                    .into_par_iter()
                    .filter(|&i| in_level(i))
                    .map(|i| seqs[i as usize])
                    .collect();
                k.par_sort_unstable();
                k
            });
            keys.iter()
                .map(|&key| level_keys.partition_point(|&x| x < key) as u64)
                .collect()
        };
        let mut by_key: Vec<u32> = (0..rest.len() as u32).collect();
        by_key.sort_unstable_by_key(|&k| keys[k as usize]);
        let mut out = vec![0u64; rest.len()];
        for (rank, &k) in by_key.iter().enumerate() {
            out[k as usize] = (before[k as usize] << 32) | rank as u64;
        }
        out
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Replayed {
    Same,

    Moved,

    Relaid,
}

fn replay_waits(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    seqs: &mut [i64],
    order: &crate::calc_state::WaitOrder,
    in_level: &(dyn Fn(u32) -> bool + Sync),
    stored: &(dyn Fn(u32) -> bool + Sync),
    mut memo: Option<(&[u32], &mut Replays)>,
) -> Option<Replayed> {
    let left_of = |i: u32| wb.model.hot(dirty[i as usize]).dirty;

    let key = memo.as_mut().map(|(rest, replays)| {
        let places = replays.places(rest, seqs, in_level);
        let left: Vec<bool> = rest.iter().map(|&i| left_of(i)).collect();
        (places, left)
    });
    let kept = match (&memo, &key) {
        (Some((_, replays)), Some(k)) => replays
            .kept
            .iter()
            .position(|r| r.0 == k.0 && r.1 == k.1)
            .map(|p| replays.kept[p].2.clone()),
        _ => None,
    };
    let waits = match kept {
        Some(w) => {
            #[cfg(debug_assertions)]
            {
                assert!(
                    w == scan_waits(wb.book(), dirty, seqs, order, stored),
                    "a kept replay is this one's"
                );
            }
            w
        }
        None => {
            let w = scan_waits(wb.book(), dirty, seqs, order, stored);
            if let (Some((_, replays)), Some((keys, left))) = (memo.as_mut(), key) {
                replays.kept.push((keys, left, w.clone()));
                if replays.kept.len() > 2 {
                    replays.kept.remove(0);
                }
            }
            w
        }
    };
    let topo = wb.calc.state.topo;
    apply_waits(wb, dirty, &waits);
    if !wb.calc.state.deferred_waits.1.is_empty() {
        return None;
    }
    let mut moved = 0;
    let mut relaid = false;
    for &(i, _, _) in &waits {
        let now = wb.model.hot(dirty[i as usize]).seq;
        if now != seqs[i as usize] {
            relaid |= in_level(i);
            seqs[i as usize] = now;
            moved += 1;
        }
    }
    if !relaid && wb.calc.state.topo - topo == moved {
        return Some(if moved > 0 {
            Replayed::Moved
        } else {
            Replayed::Same
        });
    }
    {
        use rayon::prelude::*;
        let wb_ref = wb.book();
        seqs.par_iter_mut()
            .zip(dirty.par_iter())
            .for_each(|(s, &f)| *s = wb_ref.model.hot(f).seq);
    }
    if let Some((_, replays)) = memo {
        *replays = Replays::default();
    }
    Some(Replayed::Relaid)
}

fn resort_levels(levels: &mut [Vec<u32>], seqs: &[i64]) {
    for level in levels {
        sort_by_key_exact(level, |i| seqs[i as usize]);
    }
}

fn apply_waits(wb: &mut BookMut<'_>, dirty: &[FormulaId], waits: &[(u32, u32, bool)]) {
    let after = waits.iter().filter(|w| !w.2).count();
    if wb.model.settings.multi_threaded && after >= BULK_MOVES {
        let moves: Vec<(FormulaId, FormulaId)> = waits
            .iter()
            .filter(|w| !w.2)
            .map(|&(i, j, _)| (dirty[i as usize], dirty[j as usize]))
            .collect();
        chain_after_all(wb, &moves);
        wb.calc.stats.chain_waits += after as u64;
        for &(i, j, left) in waits.iter().filter(|w| w.2) {
            let (f, p) = (dirty[i as usize], dirty[j as usize]);
            debug_assert!(left);
            let d = &mut wb.calc.state.deferred_waits;
            if d.0.insert(f, p).is_none() {
                d.1.push(f);
            }
        }
        return;
    }
    for &(i, j, left) in waits {
        let (f, p) = (dirty[i as usize], dirty[j as usize]);
        if left {
            let d = &mut wb.calc.state.deferred_waits;
            if d.0.insert(f, p).is_none() {
                d.1.push(f);
            }
        } else {
            move_waited(wb, f, p);
            wb.calc.stats.chain_waits += 1;
        }
    }
}

const BULK_MOVES: usize = 4096;

fn chain_after_all(wb: &mut BookMut<'_>, moves: &[(FormulaId, FormulaId)]) {
    const NONE: u32 = u32::MAX;
    let (ids, _) = wb
        .book()
        .chain_order(&FxHashSet::default(), &Default::default(), false);
    let slots = wb.model.formulas.len();
    let mut next = vec![NONE; slots];
    let mut prev = vec![NONE; slots];
    for w in ids.windows(2) {
        next[w[0] as usize] = w[1];
        prev[w[1] as usize] = w[0];
    }
    let mut head = ids.first().copied().unwrap_or(NONE);
    for &(f, p) in moves {
        if f == p || !wb.model.live_formula(p) || next[p as usize] == f {
            continue;
        }
        let (a, z) = (prev[f as usize], next[f as usize]);
        if a == NONE {
            head = z;
        } else {
            next[a as usize] = z;
        }
        if z != NONE {
            prev[z as usize] = a;
        }
        let n = next[p as usize];
        next[p as usize] = f;
        prev[f as usize] = p;
        next[f as usize] = n;
        if n != NONE {
            prev[n as usize] = f;
        }
    }
    let mut order = Vec::with_capacity(ids.len());
    let mut g = head;
    while g != NONE {
        order.push(g);
        g = next[g as usize];
    }
    debug_assert_eq!(order.len(), ids.len());
    wb.chain_reset(&order);
}

fn apply_deferred_wait(wb: &mut BookMut<'_>, f: FormulaId) {
    if let Some(p) = wb.calc.state.deferred_waits.0.remove(&f) {
        if live(wb.book(), f) && live(wb.book(), p) {
            move_waited(wb, f, p);
            wb.calc.stats.chain_waits += 1;
        }
    }
}

fn apply_deferred_waits(wb: &mut BookMut<'_>) {
    if wb.calc.state.deferred_waits.1.is_empty() {
        return;
    }
    let order = std::mem::take(&mut wb.calc.state.deferred_waits.1);
    for f in order {
        apply_deferred_wait(wb, f);
    }
    wb.calc.state.deferred_waits.0.clear();
}

fn release_readers(g: &mut crate::calc_state::LevelGraph, i: u32, next: &mut Vec<u32>) {
    let (lo, hi) = (
        g.start[i as usize] as usize,
        g.start[i as usize + 1] as usize,
    );
    for &j in &g.readers[lo..hi] {
        let d = &mut g.indeg[j as usize];
        if *d == u32::MAX {
            continue;
        }
        *d -= 1;
        if *d == 0 {
            next.push(j);
        }
    }
}

fn cached_levels(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    levels: &[Vec<u32>],
    min_level: usize,
    loose: Option<&[u32]>,
    report: &mut RecalcReport,
    early: &mut EarlyAggregates,
) -> Option<(usize, Resume)> {
    let mut k = 0;
    while k < levels.len() {
        let run = loose.map_or(0, |l| persistent_run(wb.book(), &levels[k..], l, early));
        let undone = if run > 0 {
            match persistent_levels(wb, dirty, &levels[k..k + run], report) {
                Run::Done => {
                    k += run;
                    continue;
                }
                Run::Stopped(m, base, recs) => {
                    k += m;
                    match fused_finish(wb, dirty, base, recs, report, |_| {}) {
                        Fused::Stored(left) => {
                            debug_assert!(!left.is_empty(), "a run stops at an unstored result");
                            return Some((k, Resume::Stored(left)));
                        }
                        Fused::Undone(results) => Some(results),
                    }
                }
            }
        } else {
            None
        };
        let level = &levels[k];
        let fused =
            loose.filter(|_| undone.is_none() && fusable(wb.book(), level.len(), min_level, early));
        let results = match undone
            .map(Fused::Undone)
            .or_else(|| fused.map(|l| fused_level(wb, dirty, level, l, report, |_| {})))
        {
            Some(Fused::Stored(left)) => {
                early.after_store(wb.book(), dirty);
                if left.is_empty() {
                    k += 1;
                    continue;
                }
                return Some((k, Resume::Stored(left)));
            }
            Some(Fused::Undone(results)) => results,
            None => {
                let (results, stats) = eval_level_with(wb.book(), dirty, level, min_level, early);
                wb.calc.stats.add(&stats);
                results
            }
        };
        if results.iter().all(|r| r.2) && plain_results(wb.book(), &results) {
            let left = fast_store(wb, dirty, results, report, |_| {});
            debug_assert!(left.is_empty(), "every result was storable");
            early.after_store(wb.book(), dirty);
            k += 1;
            continue;
        }
        return Some((k, Resume::Results(results)));
    }
    None
}

fn persistent_run(
    wb: crate::host::BookRef<'_>,
    levels: &[Vec<u32>],
    loose: &[u32],
    early: &EarlyAggregates,
) -> usize {
    if wb.calc.options.no_persistent_levels
        || levels.len() < 2
        || !early.ready.is_empty()
        || !early.waiting.is_empty()
        || !wb.calc.state.stuck_members.is_empty()
        || wb.model.precision_as_displayed()
        || wb.model.sheets.iter().any(|s| !s.spills.is_empty())
    {
        return 0;
    }
    let n = if loose.is_empty() {
        levels.len()
    } else {
        levels
            .iter()
            .position(|l| l.iter().any(|i| loose.binary_search(i).is_ok()))
            .unwrap_or(levels.len())
    };
    let formulas: usize = levels[..n].iter().map(Vec::len).sum();
    if n >= 2 && formulas >= PERSIST_MIN {
        n
    } else {
        0
    }
}

const EARLY_MAX: usize = 256;

#[derive(Default)]
struct EarlyAggregates {
    waiting: Vec<u32>,

    ready: Vec<u32>,

    results: Vec<Evaluated>,
}

impl EarlyAggregates {
    fn new(
        wb: crate::host::BookRef<'_>,
        g: &crate::calc_state::LevelGraph,
        left: &[u32],
        dirty: &[FormulaId],
        volatile_users: &FxHashSet<FormulaId>,
    ) -> Self {
        let takes = |&i: &u32| {
            let (i, f) = (i as usize, dirty[i as usize]);
            g.indeg[i] == u32::MAX
                && g.start[i] == g.start[i + 1]
                && !wb.model.formula(f).formula.volatile
                && !volatile_users.contains(&f)
                && heavy_formula(wb, f)
        };

        if wb.calc.state.bound.is_none()
            && !wb.calc.options.no_early_aggregates
            && (2..=EARLY_MAX).contains(&left.len())
            && left.iter().all(takes)
        {
            Self {
                waiting: left.to_vec(),
                ..Self::default()
            }
        } else {
            Self::default()
        }
    }

    fn after_store(&mut self, wb: crate::host::BookRef<'_>, dirty: &[FormulaId]) {
        let mut probe = Vec::new();
        let ready = &mut self.ready;
        self.waiting.retain(|&i| {
            probe.clear();
            dirty_precedents_limited(wb, dirty[i as usize], &mut probe, 0);
            let now = probe.is_empty();
            if now {
                ready.push(i);
            }
            !now
        });
    }
}

fn eval_level_with(
    wb: crate::host::BookRef<'_>,
    dirty: &[FormulaId],
    level: &[u32],
    min_level: usize,
    early: &mut EarlyAggregates,
) -> (Vec<Evaluated>, CalcStats) {
    let par = (level.len() >= min_level).then_some(16);

    let inline = min_level >= PARALLEL_MIN_LEVEL;
    if early.ready.is_empty() {
        return eval_level(wb, dirty, level, par, inline);
    }
    let batch = std::mem::take(&mut early.ready);
    let ((results, mut stats), (more, more_stats)) = rayon::join(
        || eval_level(wb, dirty, level, par, inline),
        || eval_level(wb, dirty, &batch, Some(1), false),
    );
    stats.add(&more_stats);
    early.results.extend(more);
    (results, stats)
}

fn with_early_results(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    rest: &[u32],
    early: Vec<Evaluated>,
) -> Vec<Evaluated> {
    let mut kept: rustc_hash::FxHashMap<u32, Evaluated> = early
        .into_iter()
        .filter(|r| r.2 && r.4)
        .map(|r| (r.0, r))
        .collect();
    let missing: Vec<u32> = rest
        .iter()
        .copied()
        .filter(|i| !kept.contains_key(i))
        .collect();
    #[cfg(debug_assertions)]
    {
        let again: Vec<u32> = rest
            .iter()
            .copied()
            .filter(|i| kept.contains_key(i))
            .collect();
        let (fresh, _) = eval_level(wb.book(), dirty, &again, Some(1), false);
        for r in fresh {
            let e = &kept[&r.0];
            assert!(
                e.1.same_as(&r.1) && (e.2, e.3, e.4, e.5) == (r.2, r.3, r.4, r.5),
                "an early aggregate's result is the one evaluated now"
            );
        }
    }
    wb.calc.stats.early_aggregates += (rest.len() - missing.len()) as u64;
    let (now, stats) = eval_level(wb.book(), dirty, &missing, Some(1), false);
    wb.calc.stats.add(&stats);
    let mut now = now.into_iter();
    rest.iter()
        .map(|i| match kept.remove(i) {
            Some(r) => r,
            None => now.next().expect("one result per missing formula"),
        })
        .collect()
}

fn heavy_leftovers(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    index_of: &[u32],
    volatile_users: &FxHashSet<FormulaId>,
    report: &mut RecalcReport,
    candidates: Option<Vec<u32>>,
    early: Vec<Evaluated>,
) -> bool {
    use rayon::prelude::*;
    let pass = wb.calc.state.pass;
    let live = |wb: crate::host::BookRef<'_>, f: FormulaId| {
        wb.model
            .hot
            .get(f as usize)
            .is_some_and(|h| h.dirty && h.circular_pass != pass)
    };

    if candidates.is_none()
        && wb
            .calc
            .state
            .dirty_list
            .iter()
            .any(|&f| live(wb.book(), f) && index_of.get(f as usize).is_none_or(|&i| i == u32::MAX))
    {
        return false;
    }
    let mut rest: Vec<u32> = {
        let wb_ref = wb.book();
        match candidates {
            Some(c) => c
                .into_iter()
                .filter(|&i| live(wb_ref, dirty[i as usize]))
                .collect(),
            None => (0..dirty.len() as u32)
                .into_par_iter()
                .filter(|&i| live(wb_ref, dirty[i as usize]))
                .collect(),
        }
    };
    if rest.is_empty() {
        return true;
    }
    if rest.len() < 2 || rest.len() > EARLY_MAX {
        return false;
    }
    let mut probe = Vec::new();
    for &i in &rest {
        let f = dirty[i as usize];
        probe.clear();
        dirty_precedents_limited(wb.book(), f, &mut probe, 0);
        if wb.model.formula(f).formula.volatile
            || volatile_users.contains(&f)
            || !probe.is_empty()
            || !heavy_formula(wb.book(), f)
        {
            return false;
        }
    }
    sort_by_key_exact(&mut rest, |i| wb.model.hot(dirty[i as usize]).seq);
    let results = with_early_results(wb, dirty, &rest, early);
    if !(results.iter().all(|r| r.2) && plain_results(wb.book(), &results)) {
        return false;
    }
    for (i, v, _, spill, ..) in results {
        let fid = dirty[i as usize];
        report.evaluated(wb.model.formula(fid).addr.sheet);
        wb.calc.state.read_spill = spill;
        store_result(wb, fid, v, report);
    }
    true
}

const INLINE_LEVEL_MAX: usize = 8192;

const INLINE_STEP: usize = 32;

const INLINE_BUDGET: std::time::Duration = std::time::Duration::from_micros(50);

fn eval_level(
    wb: crate::host::BookRef<'_>,
    dirty: &[FormulaId],
    level: &[u32],
    par: Option<usize>,
    inline: bool,
) -> (Vec<Evaluated>, CalcStats) {
    use rayon::prelude::*;

    struct Share<'a> {
        worker: Worker,
        total: &'a std::sync::Mutex<CalcStats>,

        _x87: xlcalc_core::x87::Scope,
    }

    #[derive(Default)]
    struct Worker {
        stats: CalcStats,

        formats: Option<crate::functions::textfmt::FormatCache>,

        ahead: crate::calc_fast::PrefetchState,
    }
    impl Drop for Share<'_> {
        fn drop(&mut self) {
            if let Ok(mut t) = self.total.lock() {
                t.add(&self.worker.stats);
            }
        }
    }

    let prefetch = !wb.calc.state.hot_list;
    let tree = |k: usize| {
        let &i = level.get(k)?;
        let c = wb
            .model
            .formulas
            .get(dirty[i as usize] as usize)?
            .as_ref()?;
        Some(std::sync::Arc::as_ptr(&c.formula))
    };

    let eval_one = |k: usize, worker: &mut Worker| {
        let i = level[k];
        if prefetch && tree(k + 1) != tree(k) {
            crate::calc_fast::prefetch_ahead_at(
                wb,
                |j| level.get(k + j).map(|&x| dirty[x as usize]),
                &mut worker.ahead,
            );
        }
        let stats = &mut worker.stats;
        let formats = worker.formats.get_or_insert_with(Default::default);
        if let Some(v) = crate::calc_fast::try_eval_worker(wb, dirty[i as usize], formats) {
            stats.fast_hits += 1;
            stats.par_hits += 1;
            let plain = plain_result(wb, dirty[i as usize], &v, false);
            let same = same_hint(wb, dirty[i as usize], &v);
            return (i, v, true, false, plain, same);
        }
        let f = wb.model.formula(dirty[i as usize]);
        let mut ctx = EvalCtx::for_formula(wb, f.addr, dirty[i as usize]);
        ctx.own = f.array.map(|_| dirty[i as usize]);
        ctx.parallel = true;
        ctx.formats = worker.formats.take();
        let v = eval_formula(&mut ctx, &f.formula.root);
        worker.formats = ctx.formats.take();

        let spill = ctx.observed.read_spill && !ctx.observed.spill_masked;
        let ok = ctx.interrupt.is_none() && !ctx.observed.read_own && !ctx.observed.needs_serial;
        let plain = ok && plain_result(wb, dirty[i as usize], &v, spill);
        worker.stats.add(&ctx.tally.take());
        let same = same_hint(wb, dirty[i as usize], &v);
        (i, v, ok, spill, plain, same)
    };
    match par {
        Some(min_len) => {
            let mut out: Vec<Evaluated> = Vec::new();
            let mut stats = CalcStats::default();
            if inline && level.len() < INLINE_LEVEL_MAX {
                out.reserve(level.len());
                let _x87 = xlcalc_core::x87::Scope::enter();
                let mut worker = Worker::default();

                let threads = rayon::current_num_threads() as u32;
                let budget = match threads {
                    0 | 1 => std::time::Duration::MAX,
                    t => INLINE_BUDGET * t / (t - 1),
                };
                let t0 = std::time::Instant::now();
                for k in 0..level.len() {
                    out.push(eval_one(k, &mut worker));

                    let n = out.len();
                    let over = match n {
                        1 => t0.elapsed() > budget,
                        8 => true,
                        _ => n.is_multiple_of(INLINE_STEP),
                    } && t0.elapsed() / n as u32 * (level.len() - n) as u32 > budget;
                    if over {
                        break;
                    }
                }
                stats = worker.stats;
            }
            if out.len() < level.len() {
                let total = std::sync::Mutex::new(CalcStats::default());
                let rest: Vec<Evaluated> = (out.len()..level.len())
                    .into_par_iter()
                    .with_min_len(min_len)
                    .map_init(
                        || Share {
                            worker: Worker::default(),
                            total: &total,
                            _x87: xlcalc_core::x87::Scope::enter(),
                        },
                        |share, k| eval_one(k, &mut share.worker),
                    )
                    .collect();
                stats.add(&total.into_inner().unwrap_or_default());
                if out.is_empty() {
                    out = rest;
                } else {
                    out.extend(rest);
                }
            }
            (out, stats)
        }
        None => {
            let mut worker = Worker::default();
            let out = (0..level.len()).map(|k| eval_one(k, &mut worker)).collect();
            (out, worker.stats)
        }
    }
}

fn same_hint(wb: crate::host::BookRef<'_>, fid: FormulaId, v: &Value) -> Option<bool> {
    let Value::Array(a) = v else {
        return None;
    };
    let f = wb.model.formula(fid);
    (a.data.len() > 1 && matches!(f.value, Value::Array(_)) && !wb.calc.options.no_fast_spill_store)
        .then(|| f.value.same_as(v))
}

fn plain_results(wb: crate::host::BookRef<'_>, results: &[Evaluated]) -> bool {
    use rayon::prelude::*;
    if !wb.calc.state.stuck_members.is_empty()
        || wb.model.precision_as_displayed()
        || wb.model.sheets.iter().any(|s| !s.spills.is_empty())
    {
        return false;
    }
    if results.len() >= PARALLEL_MIN_DIRTY {
        results.par_iter().all(|r| !r.2 || r.4)
    } else {
        results.iter().all(|r| !r.2 || r.4)
    }
}

pub(crate) fn plain_result(
    wb: crate::host::BookRef<'_>,
    fid: FormulaId,
    v: &Value,
    spill: bool,
) -> bool {
    let h = wb.model.hot(fid);
    !matches!(v, Value::Array(_))
        && !spill
        && !h.shaped()
        && !h.spill_src
        && !crate::eval::refs::is_huge_missing_root(wb, fid)
}

fn fast_store(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    results: Vec<Evaluated>,
    report: &mut RecalcReport,
    mut after: impl FnMut(u32),
) -> Vec<u32> {
    use rayon::prelude::*;

    struct Slots<T>(*mut T);

    unsafe impl<T> Send for Slots<T> {}

    unsafe impl<T> Sync for Slots<T> {}

    let par = results.len() >= PARALLEL_MIN_DIRTY;
    let all = if par {
        results.par_iter().with_min_len(4096).all(|r| r.2)
    } else {
        results.iter().all(|r| r.2)
    };
    let mut ranks: Vec<u32> = Vec::new();
    let mut stored_n = 0u32;

    let mut skipped = Vec::new();
    if all {
        stored_n = results.len() as u32;
    } else {
        ranks.reserve(results.len());
        for r in &results {
            if r.2 {
                stored_n += 1;
                ranks.push(stored_n);
            } else {
                ranks.push(0);
                skipped.push(r.0);
            }
        }
    }
    let base = wb.calc.state.stores;
    let len = wb.model.formulas.len();

    wb.calc.state.stores = base + stored_n as u64;
    #[cfg(debug_assertions)]
    {
        debug_assert!(
            results.iter().all(|r| (r.0 as usize) < dirty.len()),
            "indices into `dirty`"
        );
        let mut ids: Vec<FormulaId> = results.iter().map(|r| dirty[r.0 as usize]).collect();
        ids.sort_unstable();
        debug_assert!(
            ids.windows(2).all(|w| w[0] < w[1]),
            "the results must hold distinct formulas"
        );
    }
    assert_eq!(wb.model.hot.len(), len);
    let slots = Slots(wb.model.formulas.as_mut_ptr());
    let hots = Slots(wb.model.hot.as_mut_ptr());

    let ranks = &ranks;
    let write = |(k, (i, v, ..)): (usize, Evaluated)| {
        let rank = if all { k as u32 + 1 } else { ranks[k] };
        let fid = dirty[i as usize] as usize;
        assert!(fid < len);
        let (slots, hots) = (&slots, &hots);

        let slot = unsafe { &mut *slots.0.add(fid) };

        let h = unsafe { &mut *hots.0.add(fid) };
        let f = slot.as_mut().expect("a dirty formula is live");
        if rank == 0 {
            return (0, false, false, h.addr(), false, i);
        }
        let changed = !f.value.same_as(&v);
        let was_dirty = h.dirty;

        let moved = changed || h.spill_src;

        debug_assert!(!h.shaped() && !matches!(v, Value::Array(_)));
        f.value = v;
        h.spill_kept = false;
        h.member_retry = false;
        h.spill_src = false;
        f.stored = base + rank as u64;
        h.dirty = false;
        (rank, changed, was_dirty, h.addr(), moved, i)
    };
    let done: Vec<(u32, bool, bool, CellAddr, bool, u32)> = if par {
        results.into_par_iter().enumerate().map(write).collect()
    } else {
        results.into_iter().enumerate().map(write).collect()
    };

    let mut gone = DirtyWords::default();
    let mut cur: Option<(SheetId, usize)> = None;
    let remove = |wb: &mut BookMut<'_>, (at, col, base, bits): DirtyWord| {
        wb.model.sheets[at].dirty.remove_bits(base, col, bits);
    };

    let mut last_sheet = None;
    for d in &done {
        if last_sheet != Some(d.3.sheet) {
            last_sheet = Some(d.3.sheet);
            report.evaluated(d.3.sheet);
        } else {
            report.evaluations += 1;
        }
    }
    report
        .changed
        .reserve(done.iter().filter(|d| d.0 != 0 && d.1).count());
    for &(rank, changed, was_dirty, addr, moved, _) in &done {
        if rank == 0 {
            continue;
        }
        if moved {
            if let Some(sh) = wb.model.sheet_mut(addr.sheet) {
                sh.cells.note_value(addr.row, addr.col);
            }
        }
        if changed {
            report.changed.push(addr);
        }
        if was_dirty {
            let at = match cur {
                Some((s, at)) if s == addr.sheet => at,
                _ => {
                    let Some(at) = wb.model.sheets.iter().position(|s| s.id == addr.sheet) else {
                        cur = None;
                        continue;
                    };
                    cur = Some((addr.sheet, at));
                    at
                }
            };
            if let Some(w) = gone.add(at, addr.col, addr.row) {
                remove(wb, w);
            }
        }
    }
    for w in std::mem::take(&mut gone.words) {
        remove(wb, w);
    }
    for d in &done {
        if d.0 != 0 {
            after(d.5);
        }
    }
    skipped
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum FusedKind {
    Stored,

    Unstored,

    Other,
}

struct FusedRec {
    v: Value,

    old_stored: u64,
    addr: CellAddr,

    i: u32,
    kind: FusedKind,

    changed: bool,

    was_dirty: bool,
    was_kept: bool,
    was_retry: bool,

    spill: bool,
    same: Option<bool>,
}

enum Fused {
    Stored(Vec<u32>),

    Undone(Vec<Evaluated>),
}

enum Resume {
    Results(Vec<Evaluated>),
    Stored(Vec<u32>),
}

fn fusable(
    wb: crate::host::BookRef<'_>,
    len: usize,
    min_level: usize,
    early: &EarlyAggregates,
) -> bool {
    len >= min_level
        && len * 8 >= wb.model.formulas.len()
        && early.ready.is_empty()
        && wb.calc.state.stuck_members.is_empty()
        && !wb.model.precision_as_displayed()
        && !wb.model.sheets.iter().any(|s| !s.spills.is_empty())
}

fn names_static(wb: &mut BookMut<'_>) -> bool {
    let names = &wb.model.names;
    let stamp = (names as *const _ as usize, names.epoch());
    if let Some((p, e, s)) = wb.calc.state.names_static {
        if (p, e) == stamp {
            return s;
        }
    }
    let s = names.iter().all(|d| {
        let mut flat = true;
        xlcalc_formula::formula::walk(&d.formula.root, &mut |n| {
            flat = flat && !matches!(n, Node::Name { .. } | Node::NamedCall { .. });
        });
        flat && tree_reads_static(&d.formula.root)
    });
    wb.calc.state.names_static = Some((stamp.0, stamp.1, s));
    s
}

fn fused_static(wb: crate::host::BookRef<'_>, fid: FormulaId, names_static: bool) -> bool {
    use crate::calc_fast::{tree_shape, SHAPE_NAMEISH, SHAPE_STATIC};
    let f = wb.model.formula(fid);
    let bits = tree_shape(&f.formula);
    if bits & SHAPE_STATIC == 0 {
        return false;
    }
    if bits & SHAPE_NAMEISH == 0 || (names_static && !f.formula.has_named_call()) {
        return true;
    }
    reads_static_only(wb, &f.formula.root, f.addr.sheet, 0)
}

const FUSED_TAIL_CHUNK: usize = 8192;

struct RawSlots<T>(*mut T);

unsafe impl<T> Send for RawSlots<T> {}

unsafe impl<T> Sync for RawSlots<T> {}

#[derive(Default)]
struct FusedWorker {
    stats: CalcStats,
    formats: Option<crate::functions::textfmt::FormatCache>,
    ahead: crate::calc_fast::PrefetchState,
}

struct FusedCtx<'a> {
    book: crate::host::BookRef<'a>,
    dirty: &'a [FormulaId],
    slots: &'a RawSlots<Option<xlcalc_model::workbook::FormulaCell>>,
    hots: &'a RawSlots<xlcalc_model::workbook::Hot>,

    prefetch: bool,
}

impl FusedRec {
    fn blank(i: u32) -> FusedRec {
        FusedRec {
            v: Value::Blank,
            old_stored: 0,
            addr: CellAddr::new(SheetId(0), 0, 0),
            i,
            kind: FusedKind::Unstored,
            changed: false,
            was_dirty: false,
            was_kept: false,
            was_retry: false,
            spill: false,
            same: None,
        }
    }
}

fn fused_block(
    cx: &FusedCtx<'_>,
    w: &mut FusedWorker,
    level: &[u32],
    (from, to): (usize, usize),
    base: u64,
    skip: &[usize],
    mut put: impl FnMut(FusedRec),
) {
    let (book, dirty) = (cx.book, cx.dirty);

    let tree = |k: usize| {
        let c = book
            .model
            .formulas
            .get(dirty[level[k] as usize] as usize)?
            .as_ref()?;
        Some(std::sync::Arc::as_ptr(&c.formula))
    };
    #[cfg(debug_assertions)]
    let guard = book.model.fused_guard.as_ref();
    for k in from..to {
        let i = level[k];
        if skip.binary_search(&k).is_ok() {
            put(FusedRec::blank(i));
            continue;
        }

        if cx.prefetch && (k + 1 >= to || tree(k + 1) != tree(k)) {
            crate::calc_fast::prefetch_ahead_owned(
                book,
                |j| level.get(k + j).map(|&x| dirty[x as usize]),
                to - 1 - k,
                &mut w.ahead,
            );
        }
        #[cfg(debug_assertions)]
        let held = guard.map(|g| g.claim(dirty[i as usize]));
        put(fused_one(cx, w, base + k as u64 + 1, i));
        #[cfg(debug_assertions)]
        if let (Some(g), Some(was)) = (guard, held) {
            g.release(dirty[i as usize], was);
        }
    }
}

fn fused_one(cx: &FusedCtx<'_>, w: &mut FusedWorker, stamp: u64, i: u32) -> FusedRec {
    let book = cx.book;
    let fid = cx.dirty[i as usize];
    let mut rec = FusedRec::blank(i);
    rec.addr = book.model.hot(fid).addr();
    let formats = w.formats.get_or_insert_with(Default::default);
    let (v, ok, spill, plain) = if let Some(v) =
        crate::calc_fast::try_eval_worker(book, fid, formats)
    {
        w.stats.fast_hits += 1;
        w.stats.par_hits += 1;
        let plain = plain_result(book, fid, &v, false);
        (v, true, false, plain)
    } else {
        let f = book.model.formula(fid);
        let mut ctx = EvalCtx::for_formula(book, f.addr, fid);
        ctx.own = f.array.map(|_| fid);
        ctx.parallel = true;
        ctx.formats = w.formats.take();
        let v = eval_formula(&mut ctx, &f.formula.root);
        w.formats = ctx.formats.take();

        let spill = ctx.observed.read_spill && !ctx.observed.spill_masked;
        let ok = ctx.interrupt.is_none() && !ctx.observed.read_own && !ctx.observed.needs_serial;
        let plain = ok && plain_result(book, fid, &v, spill);
        w.stats.add(&ctx.tally.take());
        (v, ok, spill, plain)
    };
    if !plain {
        rec.same = same_hint(book, fid, &v);
        rec.v = v;
        rec.spill = spill;
        rec.kind = if ok {
            FusedKind::Other
        } else {
            FusedKind::Unstored
        };
        return rec;
    }

    let slot = unsafe { &mut *cx.slots.0.add(fid as usize) };

    let h = unsafe { &mut *cx.hots.0.add(fid as usize) };
    let f = slot.as_mut().expect("a dirty formula is live");

    debug_assert!(!h.shaped() && !h.spill_src && !matches!(v, Value::Array(_)));
    rec.changed = !f.value.same_as(&v);
    rec.v = std::mem::replace(&mut f.value, v);
    rec.old_stored = std::mem::replace(&mut f.stored, stamp);
    rec.was_dirty = std::mem::replace(&mut h.dirty, false);
    rec.was_kept = std::mem::replace(&mut h.spill_kept, false);
    rec.was_retry = std::mem::replace(&mut h.member_retry, false);
    rec.kind = FusedKind::Stored;
    rec
}

fn fused_chunk(len: usize, threads: usize) -> usize {
    (len / (threads.max(1) * 16)).clamp(16, 256)
}

fn fused_level(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    level: &[u32],
    loose: &[u32],
    report: &mut RecalcReport,
    after: impl FnMut(u32),
) -> Fused {
    use rayon::prelude::*;

    struct Share<'a> {
        worker: FusedWorker,
        total: &'a std::sync::Mutex<CalcStats>,

        _x87: xlcalc_core::x87::Scope,
    }
    impl Drop for Share<'_> {
        fn drop(&mut self) {
            if let Ok(mut t) = self.total.lock() {
                t.add(&self.worker.stats);
            }
        }
    }
    let len = wb.model.formulas.len();
    assert_eq!(wb.model.hot.len(), len);
    assert!(level.iter().all(|&i| (i as usize) < dirty.len()));

    let pre_at: Vec<usize> = if loose.is_empty() {
        Vec::new()
    } else {
        (0..level.len())
            .filter(|&k| loose.binary_search(&level[k]).is_ok())
            .collect()
    };
    let pre = if pre_at.is_empty() {
        Vec::new()
    } else {
        let ids: Vec<u32> = pre_at.iter().map(|&k| level[k]).collect();
        let (r, stats) = eval_level(wb.book(), dirty, &ids, Some(16), false);
        wb.calc.stats.add(&stats);
        r
    };
    #[cfg(debug_assertions)]
    {
        let mut ids: Vec<FormulaId> = level.iter().map(|&i| dirty[i as usize]).collect();
        ids.sort_unstable();
        assert!(
            ids.windows(2).all(|w| w[0] < w[1]),
            "the level holds distinct formulas"
        );
        wb.model.fused_guard = Some(xlcalc_model::workbook::FusedGuard::new(len, ids));
    }

    let base = wb.calc.state.stores;
    wb.calc.state.stores = base + level.len() as u64;
    let slots = RawSlots(wb.model.formulas.as_mut_ptr());
    let hots = RawSlots(wb.model.hot.as_mut_ptr());
    let total = std::sync::Mutex::new(CalcStats::default());

    let mut recs: Vec<FusedRec> = Vec::with_capacity(level.len());
    {
        let cx = FusedCtx {
            book: wb.book(),
            dirty,
            slots: &slots,
            hots: &hots,
            prefetch: !wb.calc.state.hot_list,
        };
        let (cx, pre_at) = (&cx, &pre_at[..]);
        let chunk = fused_chunk(level.len(), rayon::current_num_threads());
        recs.spare_capacity_mut()[..level.len()]
            .par_chunks_mut(chunk)
            .enumerate()
            .for_each_init(
                || Share {
                    worker: FusedWorker::default(),
                    total: &total,
                    _x87: xlcalc_core::x87::Scope::enter(),
                },
                |share, (c, out)| {
                    let from = c * chunk;
                    let mut j = 0;
                    let at = (from, from + out.len());
                    fused_block(cx, &mut share.worker, level, at, base, pre_at, |r| {
                        out[j].write(r);
                        j += 1;
                    });
                    assert_eq!(j, out.len(), "one record per formula");
                },
            );
    }

    unsafe { recs.set_len(level.len()) };
    #[cfg(debug_assertions)]
    {
        wb.model.fused_guard = None;
    }
    wb.calc.stats.add(&total.into_inner().unwrap_or_default());

    for (&k, (i, v, ok, spill, plain, same)) in pre_at.iter().zip(pre) {
        let fid = dirty[i as usize] as usize;
        let r = &mut recs[k];
        r.addr = wb.model.hot[fid].addr();
        if !plain {
            r.v = v;
            r.spill = spill;
            r.same = same;
            r.kind = if ok {
                FusedKind::Other
            } else {
                FusedKind::Unstored
            };
            continue;
        }
        let f = wb.model.formulas[fid]
            .as_mut()
            .expect("a dirty formula is live");
        let h = &mut wb.model.hot[fid];
        debug_assert!(!h.shaped() && !h.spill_src && !matches!(v, Value::Array(_)));
        r.changed = !f.value.same_as(&v);
        r.v = std::mem::replace(&mut f.value, v);
        r.old_stored = std::mem::replace(&mut f.stored, base + k as u64 + 1);
        r.was_dirty = std::mem::replace(&mut h.dirty, false);
        r.was_kept = std::mem::replace(&mut h.spill_kept, false);
        r.was_retry = std::mem::replace(&mut h.member_retry, false);
        r.kind = FusedKind::Stored;
    }
    fused_finish(wb, dirty, base, recs, report, after)
}

fn fused_finish(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    base: u64,
    mut recs: Vec<FusedRec>,
    report: &mut RecalcReport,
    mut after: impl FnMut(u32),
) -> Fused {
    use rayon::prelude::*;
    if recs
        .par_iter()
        .with_min_len(4096)
        .any(|r| r.kind == FusedKind::Other)
    {
        return Fused::Undone(fused_undo(wb, dirty, base, recs));
    }
    wb.calc.stats.fused_levels += 1;
    let unstored: Vec<u32> = recs
        .iter()
        .filter(|r| r.kind == FusedKind::Unstored)
        .map(|r| r.i)
        .collect();
    let mut stored_n = recs.len() as u64;
    if !unstored.is_empty() {
        stored_n = 0;
        for r in &recs {
            if r.kind == FusedKind::Stored {
                stored_n += 1;
                let fid = dirty[r.i as usize] as usize;
                if let Some(f) = wb.model.formulas[fid].as_mut() {
                    f.stored = base + stored_n;
                }
            }
        }
    }
    wb.calc.state.stores = base + stored_n;
    fused_tail(wb, &mut recs, report);
    for r in &recs {
        if r.kind == FusedKind::Stored {
            after(r.i);
        }
    }
    Fused::Stored(unstored)
}

fn fused_undo(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    base: u64,
    recs: Vec<FusedRec>,
) -> Vec<Evaluated> {
    wb.calc.stats.fused_undone += 1;
    wb.calc.state.stores = base;
    let mut out: Vec<Evaluated> = Vec::with_capacity(recs.len());
    for r in recs {
        let fid = dirty[r.i as usize] as usize;
        out.push(match r.kind {
            FusedKind::Stored => {
                let f = wb.model.formulas[fid]
                    .as_mut()
                    .expect("a dirty formula is live");
                let v = std::mem::replace(&mut f.value, r.v);
                f.stored = r.old_stored;
                let h = &mut wb.model.hot[fid];
                h.dirty = r.was_dirty;
                h.spill_kept = r.was_kept;
                h.member_retry = r.was_retry;

                (r.i, v, true, false, true, None)
            }
            FusedKind::Unstored => (r.i, r.v, false, r.spill, false, r.same),
            FusedKind::Other => (r.i, r.v, true, r.spill, false, r.same),
        });
    }
    out
}

fn fused_tail(wb: &mut BookMut<'_>, recs: &mut [FusedRec], report: &mut RecalcReport) {
    use rayon::prelude::*;
    let parts: Vec<TailPart> = {
        let sheets = &wb.model.sheets;
        recs.par_chunks_mut(FUSED_TAIL_CHUNK)
            .map(|chunk| {
                let mut p = TailPart::default();
                for r in chunk {
                    drop(std::mem::replace(&mut r.v, Value::Blank));
                    p.note(
                        sheets,
                        r.addr,
                        r.kind == FusedKind::Stored,
                        r.changed,
                        r.was_dirty,
                    );
                }
                p.finish()
            })
            .collect()
    };
    apply_tail(wb.model, parts, recs.len(), report);
}

#[derive(Default)]
struct TailPart {
    start: usize,

    unstored: bool,
    sheets: Vec<SheetId>,
    changed: Vec<CellAddr>,
    words: Vec<DirtyWord>,
    gone: DirtyWords,
    cur: Option<(SheetId, usize)>,
}

impl TailPart {
    #[inline]
    fn note(
        &mut self,
        sheets: &[xlcalc_model::workbook::Sheet],
        addr: CellAddr,
        stored: bool,
        changed: bool,
        was_dirty: bool,
    ) {
        if self.sheets.last() != Some(&addr.sheet) {
            self.sheets.push(addr.sheet);
        }
        if !stored {
            self.unstored = true;
            return;
        }
        if changed {
            self.changed.push(addr);
        }
        if was_dirty {
            let at = match self.cur {
                Some((s, at)) if s == addr.sheet => at,
                _ => {
                    let Some(at) = sheets.iter().position(|s| s.id == addr.sheet) else {
                        self.cur = None;
                        return;
                    };
                    self.cur = Some((addr.sheet, at));
                    at
                }
            };
            if let Some(w) = self.gone.add(at, addr.col, addr.row) {
                self.words.push(w);
            }
        }
    }

    fn finish(mut self) -> Self {
        self.words.append(&mut self.gone.words);
        self
    }
}

fn apply_tail(
    model: &mut xlcalc_model::workbook::Model,
    parts: Vec<TailPart>,
    n: usize,
    report: &mut RecalcReport,
) {
    let evaluations = report.evaluations + n;
    report
        .changed
        .reserve(parts.iter().map(|p| p.changed.len()).sum());
    for p in parts {
        for s in p.sheets {
            report.evaluated(s);
        }
        for &a in &p.changed {
            if let Some(sh) = model.sheet_mut(a.sheet) {
                sh.cells.note_value(a.row, a.col);
            }
        }

        report.changed.extend(p.changed);
        for (at, col, base, bits) in p.words {
            model.sheets[at].dirty.remove_bits(base, col, bits);
        }
    }
    report.evaluations = evaluations;
}

fn tail_part(
    chunk: &[FusedRec],
    sheets: &[xlcalc_model::workbook::Sheet],
    start: usize,
) -> TailPart {
    let mut p = TailPart {
        start,
        ..TailPart::default()
    };
    for r in chunk {
        p.note(
            sheets,
            r.addr,
            r.kind == FusedKind::Stored,
            r.changed,
            r.was_dirty,
        );
    }
    p.finish()
}

const PERSIST_SOLO: usize = 32;

const PERSIST_MIN: usize = PARALLEL_MIN_DIRTY;

const RUN_END: usize = usize::MAX / 2;

const RUN_GEN_DONE: u64 = u32::MAX as u64;
const RUN_GEN_STOP: u64 = 1 << 31;

fn run_block(len: usize, threads: usize) -> usize {
    (len / (threads.max(1) * 4)).clamp(8, 256)
}

struct RunShared<'a> {
    levels: &'a [Vec<u32>],

    bases: &'a [u64],
    threads: usize,

    cursor: std::sync::atomic::AtomicU64,

    block: std::sync::atomic::AtomicUsize,

    done: std::sync::atomic::AtomicUsize,

    parts: std::sync::Mutex<Vec<TailPart>>,

    poisoned: std::sync::atomic::AtomicBool,

    sleep: std::sync::Mutex<()>,
    wake: std::sync::Condvar,
    sleepers: std::sync::atomic::AtomicUsize,

    active: std::sync::atomic::AtomicUsize,
    pending: std::sync::atomic::AtomicUsize,

    model: RawSlots<xlcalc_model::workbook::Model>,
    report: RawSlots<RecalcReport>,
}

impl RunShared<'_> {
    fn publish(&self, epoch: usize) {
        use std::sync::atomic::Ordering::SeqCst;
        let gen = match epoch {
            RUN_END => RUN_GEN_DONE,
            e if e > RUN_END => RUN_GEN_STOP | (e - RUN_END - 1) as u64,
            e => e as u64,
        };
        self.done.store(0, SeqCst);
        self.cursor.store(gen << 32, SeqCst);
        if self.sleepers.load(SeqCst) > 0 {
            let _g = self.sleep.lock();
            self.wake.notify_all();
        }
    }

    fn wait(&self, gen: u64, bounded: bool) -> Waited {
        use std::sync::atomic::Ordering::{Acquire, Relaxed, SeqCst};
        let moved = || {
            if self.poisoned.load(Relaxed) {
                Some(Waited::Poisoned)
            } else {
                (self.cursor.load(Acquire) >> 32 != gen).then_some(Waited::Moved)
            }
        };
        for _ in 0..RUN_SPIN {
            if let Some(m) = moved() {
                return m;
            }
            std::hint::spin_loop();
        }
        for _ in 0..RUN_YIELDS {
            if let Some(m) = moved() {
                return m;
            }
            std::thread::yield_now();
        }
        let start = std::time::Instant::now();
        let mut g = self.sleep.lock().unwrap_or_else(|e| e.into_inner());
        self.sleepers.fetch_add(1, SeqCst);
        let m = loop {
            if self.poisoned.load(SeqCst) {
                break Waited::Poisoned;
            }
            if self.cursor.load(SeqCst) >> 32 != gen {
                break Waited::Moved;
            }
            if !bounded {
                g = self.wake.wait(g).unwrap_or_else(|e| e.into_inner());
                continue;
            }
            let Some(left) = RUN_IDLE.checked_sub(start.elapsed()) else {
                break Waited::Idle;
            };
            g = self
                .wake
                .wait_timeout(g, left)
                .unwrap_or_else(|e| e.into_inner())
                .0;
        };
        self.sleepers.fetch_sub(1, SeqCst);
        m
    }
}

#[derive(PartialEq, Eq)]
enum Waited {
    Moved,

    Poisoned,

    Idle,
}

const RUN_SPIN: usize = 2000;
const RUN_YIELDS: usize = 50;

const RUN_IDLE: std::time::Duration = std::time::Duration::from_millis(2);

struct RunEnv<'a> {
    run: &'a RunShared<'a>,
    cx: &'a FusedCtx<'a>,
    total: &'a std::sync::Mutex<CalcStats>,

    out: &'a std::sync::Mutex<Vec<RunRecs>>,
}

type RunRecs = (usize, Vec<(usize, Vec<FusedRec>)>);

struct RunShare<'a> {
    worker: FusedWorker,
    total: &'a std::sync::Mutex<CalcStats>,

    _x87: xlcalc_core::x87::Scope,
}

impl Drop for RunShare<'_> {
    fn drop(&mut self) {
        if let Ok(mut t) = self.total.lock() {
            t.add(&self.worker.stats);
        }
    }
}

fn run_top_up<'s>(s: &rayon::Scope<'s>, env: &'s RunEnv<'s>) {
    use std::sync::atomic::Ordering::SeqCst;
    let run = env.run;
    let have = run.active.load(SeqCst) + run.pending.load(SeqCst);
    for _ in have..run.threads {
        run.pending.fetch_add(1, SeqCst);
        s.spawn(move |s| {
            run.active.fetch_add(1, SeqCst);
            run.pending.fetch_sub(1, SeqCst);
            let mut share = RunShare {
                worker: FusedWorker::default(),
                total: env.total,
                _x87: xlcalc_core::x87::Scope::enter(),
            };
            run_worker(s, env, &mut share.worker, false);
        });
    }
}

struct RunPoison<'a, 'b>(&'a RunShared<'b>);

impl Drop for RunPoison<'_, '_> {
    fn drop(&mut self) {
        if std::thread::panicking() {
            self.0
                .poisoned
                .store(true, std::sync::atomic::Ordering::SeqCst);
            let _g = self.0.sleep.lock();
            self.0.wake.notify_all();
        }
    }
}

enum Run {
    Done,

    Stopped(usize, u64, Vec<FusedRec>),
}

fn run_advance(
    run: &RunShared<'_>,
    cx: &FusedCtx<'_>,
    w: &mut FusedWorker,
    done: Option<usize>,
) -> (usize, Option<Vec<FusedRec>>) {
    use std::sync::atomic::Ordering::Relaxed;

    let report = unsafe { &mut *run.report.0 };
    let levels = run.levels;
    #[cfg(debug_assertions)]
    let guard = cx.book.model.fused_guard.as_ref();
    #[cfg(debug_assertions)]
    let moved = |from: Option<usize>, to: Option<usize>| {
        if let Some(g) = guard {
            let ids = |l: Option<usize>| {
                l.map(|l| &levels[l][..])
                    .unwrap_or(&[])
                    .iter()
                    .map(|&i| cx.dirty[i as usize])
            };
            g.next_level(ids(from), ids(to));
        }
    };
    let mut next = match done {
        Some(l) => {
            let mut parts =
                std::mem::take(&mut *run.parts.lock().unwrap_or_else(|e| e.into_inner()));
            if parts.iter().any(|p| p.unstored) {
                return (RUN_END + 1 + l, None);
            }
            parts.sort_unstable_by_key(|p| p.start);

            let model = unsafe { &mut *run.model.0 };
            apply_tail(model, parts, levels[l].len(), report);
            l + 1
        }
        None => 0,
    };
    #[cfg(debug_assertions)]
    moved(done, None);
    loop {
        let Some(level) = levels.get(next) else {
            return (RUN_END, None);
        };
        if level.len() >= PERSIST_SOLO && run.threads > 1 {
            #[cfg(debug_assertions)]
            moved(None, Some(next));
            run.block
                .store(run_block(level.len(), run.threads), Relaxed);
            return (next, None);
        }
        #[cfg(debug_assertions)]
        moved(None, Some(next));
        let mut recs = Vec::with_capacity(level.len());
        fused_block(cx, w, level, (0, level.len()), run.bases[next], &[], |r| {
            recs.push(r)
        });
        #[cfg(debug_assertions)]
        moved(Some(next), None);
        let p = tail_part(&recs, &cx.book.model.sheets, 0);
        if p.unstored {
            return (RUN_END + 1 + next, Some(recs));
        }

        let model = unsafe { &mut *run.model.0 };
        apply_tail(model, vec![p], level.len(), report);
        drop(recs);
        next += 1;
    }
}

fn run_worker<'s>(s: &rayon::Scope<'s>, env: &'s RunEnv<'s>, w: &mut FusedWorker, caller: bool) {
    use std::sync::atomic::Ordering::{AcqRel, Acquire, Relaxed, SeqCst};
    let (run, cx) = (env.run, env.cx);
    let _poison = RunPoison(run);

    let mut mine: Vec<(usize, Vec<FusedRec>)> = Vec::new();
    let mut mine_level = usize::MAX;
    let leave = |mine: Vec<(usize, Vec<FusedRec>)>, level: usize| {
        if !mine.is_empty() {
            env.out
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .push((level, mine));
        }
        if !caller {
            run.active.fetch_sub(1, SeqCst);
        }
    };
    loop {
        let c = run.cursor.load(Acquire);
        let gen = c >> 32;
        if gen == RUN_GEN_DONE {
            return leave(Vec::new(), 0);
        }
        if gen & RUN_GEN_STOP != 0 {
            let stopped = (gen & !RUN_GEN_STOP) as usize;
            if stopped != mine_level {
                mine.clear();
            }
            return leave(mine, mine_level);
        }
        let l = gen as usize;
        if l != mine_level {
            mine.clear();
            mine_level = usize::MAX;
        }
        let level = &run.levels[l];
        let len = level.len();
        let at = (c & u32::MAX as u64) as usize;
        if at >= len {
            match run.wait(gen, !caller) {
                Waited::Moved => continue,
                Waited::Poisoned => return leave(Vec::new(), 0),
                Waited::Idle => {
                    run.active.fetch_sub(1, SeqCst);
                    if run.cursor.load(SeqCst) >> 32 == gen {
                        if !mine.is_empty() {
                            env.out
                                .lock()
                                .unwrap_or_else(|e| e.into_inner())
                                .push((mine_level, mine));
                        }
                        return;
                    }
                    run.active.fetch_add(1, SeqCst);
                    continue;
                }
            }
        }

        let e = (at + run.block.load(Relaxed)).min(len);
        if run
            .cursor
            .compare_exchange_weak(c, gen << 32 | e as u64, AcqRel, Relaxed)
            .is_err()
        {
            continue;
        }
        let mut recs = Vec::with_capacity(e - at);
        fused_block(cx, w, level, (at, e), run.bases[l], &[], |r| recs.push(r));
        let p = tail_part(&recs, &cx.book.model.sheets, at);
        run.parts.lock().unwrap_or_else(|e| e.into_inner()).push(p);
        mine.push((at, recs));
        mine_level = l;
        if run.done.fetch_add(e - at, AcqRel) + (e - at) == len {
            let (next, solo) = run_advance(run, cx, w, Some(l));
            run.publish(next);
            if let Some(recs) = solo {
                return leave(vec![(0, recs)], next - RUN_END - 1);
            }
            if next < RUN_END {
                run_top_up(s, env);
            }
        }
    }
}

fn persistent_levels(
    wb: &mut BookMut<'_>,
    dirty: &[FormulaId],
    levels: &[Vec<u32>],
    report: &mut RecalcReport,
) -> Run {
    let len = wb.model.formulas.len();
    assert_eq!(wb.model.hot.len(), len);
    assert!(levels.iter().flatten().all(|&i| (i as usize) < dirty.len()));
    #[cfg(debug_assertions)]
    {
        let mut ids: Vec<FormulaId> = levels
            .iter()
            .flatten()
            .map(|&i| dirty[i as usize])
            .collect();
        ids.sort_unstable();
        assert!(
            ids.windows(2).all(|w| w[0] < w[1]),
            "the levels hold distinct formulas"
        );
        wb.model.fused_guard = Some(xlcalc_model::workbook::FusedGuard::new(len, []));
    }
    wb.calc.stats.persistent_runs += 1;

    let base = wb.calc.state.stores;
    let mut bases = Vec::with_capacity(levels.len());
    let mut at = base;
    for l in levels {
        bases.push(at);
        at += l.len() as u64;
    }
    wb.calc.state.stores = at;
    let threads = rayon::current_num_threads();
    let total = std::sync::Mutex::new(CalcStats::default());
    let model: *mut xlcalc_model::workbook::Model = &mut *wb.model;

    let (slots, hots) = unsafe {
        (
            RawSlots((*model).formulas.as_mut_ptr()),
            RawSlots((*model).hot.as_mut_ptr()),
        )
    };
    let prefetch = !wb.calc.state.hot_list;
    let run = RunShared {
        levels,
        bases: &bases,
        threads,
        cursor: std::sync::atomic::AtomicU64::new(RUN_GEN_DONE << 32),
        block: std::sync::atomic::AtomicUsize::new(0),
        done: std::sync::atomic::AtomicUsize::new(0),
        parts: std::sync::Mutex::new(Vec::new()),
        poisoned: std::sync::atomic::AtomicBool::new(false),
        sleep: std::sync::Mutex::new(()),
        wake: std::sync::Condvar::new(),
        sleepers: std::sync::atomic::AtomicUsize::new(0),
        active: std::sync::atomic::AtomicUsize::new(1),
        pending: std::sync::atomic::AtomicUsize::new(0),
        model: RawSlots(model),
        report: RawSlots(report),
    };
    let stopped: Option<(usize, Vec<FusedRec>)> = {
        let cx = FusedCtx {
            book: crate::host::BookRef {
                model: unsafe { &*model },
                calc: &*wb.calc,
            },
            dirty,
            slots: &slots,
            hots: &hots,
            prefetch,
        };
        let (cx, run) = (&cx, &run);

        let mut first = RunShare {
            worker: FusedWorker::default(),
            total: &total,
            _x87: xlcalc_core::x87::Scope::enter(),
        };
        let (epoch, solo) = run_advance(run, cx, &mut first.worker, None);
        if let Some(recs) = solo {
            Some((epoch - RUN_END - 1, recs))
        } else if epoch >= RUN_END {
            None
        } else {
            run.publish(epoch);

            let out: std::sync::Mutex<Vec<RunRecs>> = Default::default();
            let env = RunEnv {
                run,
                cx,
                total: &total,
                out: &out,
            };
            let env = &env;
            rayon::in_place_scope(|s| {
                run_top_up(s, env);
                run_worker(s, env, &mut first.worker, true);
            });
            drop(first);
            let gen = run.cursor.load(std::sync::atomic::Ordering::SeqCst) >> 32;
            (gen != RUN_GEN_DONE).then(|| {
                debug_assert!(gen & RUN_GEN_STOP != 0, "a run ends done or stopped");
                let m = (gen & !RUN_GEN_STOP) as usize;
                let mut blocks: Vec<(usize, Vec<FusedRec>)> = out
                    .into_inner()
                    .unwrap_or_else(|e| e.into_inner())
                    .into_iter()
                    .filter(|r| r.0 == m)
                    .flat_map(|r| r.1)
                    .collect();
                blocks.sort_unstable_by_key(|b| b.0);
                let recs = blocks.into_iter().flat_map(|b| b.1).collect();
                (m, recs)
            })
        }
    };
    #[cfg(debug_assertions)]
    {
        wb.model.fused_guard = None;
    }
    wb.calc.stats.add(&total.into_inner().unwrap_or_default());
    match stopped {
        None => {
            wb.calc.stats.fused_levels += levels.len() as u64;
            Run::Done
        }
        Some((m, recs)) => {
            wb.calc.stats.fused_levels += m as u64;
            wb.calc.state.stores = bases[m];
            Run::Stopped(m, bases[m], recs)
        }
    }
}

const MIN_PRECOMPUTED_RUN: usize = 256;

fn store_precomputed_run(
    wb: &mut BookMut<'_>,
    todo: &[FormulaId],
    i: usize,
    report: &mut RecalcReport,
    budget: usize,
) -> Result<usize, usize> {
    use rayon::prelude::*;
    use std::sync::atomic::Ordering::Relaxed;

    if !wb.calc.state.stuck_members.is_empty()
        || wb.model.precision_as_displayed()
        || wb.model.sheets.iter().any(|s| !s.spills.is_empty())
    {
        return Err(todo.len());
    }

    let room = budget.saturating_sub(report.evaluations);
    let mut state = wb.calc.state.rng.load(Relaxed);

    let mut run: Vec<(u32, u32)> = Vec::new();
    let mut last_seq = i64::MIN;
    let mut end = i;
    let mut facts: Vec<RunFact> = Vec::new();
    let mut chunk = MIN_PRECOMPUTED_RUN;
    'scan: while end < todo.len() {
        let part = &todo[end..todo.len().min(end + chunk)];
        let book = wb.book();
        if run.len() < MIN_PRECOMPUTED_RUN {
            facts.clear();
            facts.extend(part.iter().map(|&fid| run_fact(book, fid)));
        } else {
            part.par_iter()
                .with_min_len(1024)
                .map(|&fid| run_fact(book, fid))
                .collect_into_vec(&mut facts);
        }
        for fact in &facts {
            match *fact {
                RunFact::Skip => {}
                RunFact::Stop => break 'scan,
                RunFact::Ready {
                    seq,
                    entry,
                    base,
                    draws,
                } => {
                    if run.len() >= room || seq <= last_seq || (draws > 0 && state != base) {
                        break 'scan;
                    }
                    if draws > 0 {
                        state = base.wrapping_add(crate::volpre::GAMMA.wrapping_mul(draws as u64));
                    }
                    last_seq = seq;
                    run.push((end as u32, entry));
                }
            }
            end += 1;
        }
        chunk = (chunk * 2).min(1 << 16);
    }
    if run.len() < MIN_PRECOMPUTED_RUN {
        return Err(end.max(i + 1));
    }
    if !wb.calc.state.host_volatile.is_empty() {
        for &(k, _) in &run {
            note_host_volatile(wb, todo[k as usize], None);
        }
    }

    wb.calc.state.rng.store(state, Relaxed);
    wb.calc.state.read_spill = false;
    wb.calc.stats.ahead_run_stores += run.len() as u64;
    if wb.calc.options.no_vol_164 {
        let results: Vec<Evaluated> = wb
            .calc
            .state
            .pre
            .take_entries(&run, |k, v| (k, v, true, false, true, None));
        let skipped = fast_store(wb, todo, results, report, |_| {});
        debug_assert!(skipped.is_empty());
    } else {
        store_run_fused(wb, todo, &run, report);
        wb.calc.stats.ahead_run_fused += run.len() as u64;
    }
    Ok(end)
}

fn store_run_fused(
    wb: &mut BookMut<'_>,
    todo: &[FormulaId],
    run: &[(u32, u32)],
    report: &mut RecalcReport,
) {
    struct Slots<T>(*mut T);

    unsafe impl<T> Send for Slots<T> {}

    unsafe impl<T> Sync for Slots<T> {}
    let len = wb.model.formulas.len();
    assert_eq!(wb.model.hot.len(), len);
    #[cfg(debug_assertions)]
    {
        let mut ids: Vec<FormulaId> = run.iter().map(|&(k, _)| todo[k as usize]).collect();
        ids.sort_unstable();
        debug_assert!(
            ids.windows(2).all(|w| w[0] < w[1]),
            "the run holds distinct formulas"
        );
    }

    let base = wb.calc.state.stores;
    wb.calc.state.stores = base + run.len() as u64;
    let mut pre = std::mem::take(&mut wb.calc.state.pre);
    let slots = Slots(wb.model.formulas.as_mut_ptr());
    let hots = Slots(wb.model.hot.as_mut_ptr());
    let parts: Vec<TailPart> = {
        let sheets = &wb.model.sheets[..];
        let (slots, hots) = (&slots, &hots);
        pre.take_run(run, FUSED_TAIL_CHUNK, |start, taken| {
            let mut p = TailPart::default();
            for (j, (k, v)) in taken.enumerate() {
                let fid = todo[k as usize] as usize;
                assert!(fid < len);

                let slot = unsafe { &mut *slots.0.add(fid) };

                let h = unsafe { &mut *hots.0.add(fid) };
                let f = slot.as_mut().expect("a dirty formula is live");

                debug_assert!(!h.shaped() && !h.spill_src && !matches!(v, Value::Array(_)));
                let changed = !f.value.same_as(&v);
                let was_dirty = h.dirty;
                f.value = v;
                h.spill_kept = false;
                h.member_retry = false;
                f.stored = base + (start + j) as u64 + 1;
                h.dirty = false;
                p.note(sheets, h.addr(), true, changed, was_dirty);
            }
            p.finish()
        })
    };
    wb.calc.state.pre = pre;
    apply_tail(wb.model, parts, run.len(), report);
}

#[derive(Clone, Copy)]
enum RunFact {
    Skip,

    Stop,

    Ready {
        seq: i64,
        entry: u32,
        base: u64,
        draws: u32,
    },
}

fn run_fact(wb: crate::host::BookRef<'_>, fid: FormulaId) -> RunFact {
    let h = wb.model.hot(fid);
    if !h.dirty || h.circular_pass == wb.calc.state.pass {
        return RunFact::Skip;
    }
    if h.on_stack || h.active || h.spill_src {
        return RunFact::Stop;
    }
    if h.shaped() || waited_in_pass(wb, fid).is_some() {
        return RunFact::Stop;
    }
    match wb.calc.state.pre.plain_entry(fid) {
        Some((entry, base, draws)) => RunFact::Ready {
            seq: h.seq,
            entry,
            base,
            draws,
        },
        None => RunFact::Stop,
    }
}

fn calc_root(wb: &mut BookMut<'_>, root: FormulaId, report: &mut RecalcReport) {
    let (value, read_dirty, read_spill, host_volatile) = {
        let f = wb.model.formula(root);
        let mut ctx = EvalCtx::with_mode(&*wb, f.addr, ReadMode::Stale);
        let v = eval_formula(&mut ctx, &f.formula.root);
        (
            v,
            ctx.observed.read_dirty,
            ctx.observed.read_spill && !ctx.observed.spill_masked,
            ctx.observed.host_volatile,
        )
    };
    report.evaluated(wb.model.formula(root).addr.sheet);
    note_host_volatile(wb, root, host_volatile);
    wb.calc.state.read_spill = read_spill;
    store_result(wb, root, value, report);
    if read_dirty {
        wb.set_dirty(root, true);
        wb.calc.state.dirty_list.push(root);
    }
}

fn dirty_precedents(wb: crate::host::BookRef<'_>, fid: FormulaId, out: &mut Vec<FormulaId>) {
    dirty_precedents_limited(wb, fid, out, usize::MAX);
}

fn dirty_precedents_par(wb: crate::host::BookRef<'_>, fid: FormulaId, out: &mut Vec<FormulaId>) {
    use rayon::prelude::*;
    const BAND: u32 = 8192;
    let pass = wb.calc.state.pass;
    let takes = |g: FormulaId| {
        let f = wb.model.hot(g);
        f.dirty && !f.on_stack && f.circular_pass != pass && g != fid && !out_of_bound(wb, g)
    };
    for p in &wb.model.formula(fid).precedents {
        match p {
            Prec::Cell(s, r, c) => {
                let Some(sh) = wb.model.sheet(*s) else {
                    continue;
                };
                let g = match sh.cells.get(*r, *c) {
                    Some(Entry::Formula(g)) => Some(*g),
                    Some(Entry::Const(_)) => None,
                    None => sh.spills.owner_of(*r, *c),
                };
                out.extend(g.filter(|&g| takes(g)));
            }
            Prec::Range(s, rect) => {
                let Some(sh) = wb.model.sheet(*s) else {
                    continue;
                };

                if rect.c1 - rect.c0 >= 64 || rect.r1 - rect.r0 < 2 * BAND {
                    sh.dirty.in_rect_while(rect, |r, c| {
                        if let Some(Entry::Formula(g)) = sh.cells.get(r, c) {
                            if takes(*g) {
                                out.push(*g);
                            }
                        }
                        true
                    });
                    for (g, _) in sh.spills.intersecting(rect) {
                        if takes(g) {
                            out.push(g);
                        }
                    }
                    continue;
                }
                let bands: Vec<Rect> = (rect.c0..=rect.c1)
                    .flat_map(|c| {
                        (rect.r0..=rect.r1)
                            .step_by(BAND as usize)
                            .map(move |r| Rect {
                                r0: r,
                                c0: c,
                                r1: (r.saturating_add(BAND - 1)).min(rect.r1),
                                c1: c,
                            })
                    })
                    .collect();
                let parts: Vec<Vec<FormulaId>> = bands
                    .par_iter()
                    .map(|band| {
                        let mut v = Vec::new();
                        sh.dirty.in_rect_while(band, |r, c| {
                            if let Some(Entry::Formula(g)) = sh.cells.get(r, c) {
                                if takes(*g) {
                                    v.push(*g);
                                }
                            }
                            true
                        });
                        v
                    })
                    .collect();
                for v in parts {
                    out.extend(v);
                }
                for (g, _) in sh.spills.intersecting(rect) {
                    if takes(g) {
                        out.push(g);
                    }
                }
            }
            Prec::Name(_) => {}
        }
    }
}

pub fn dirty_precedents_limited(
    wb: crate::host::BookRef<'_>,
    fid: FormulaId,
    out: &mut Vec<FormulaId>,
    limit: usize,
) {
    let pass = wb.calc.state.pass;
    let consider = |g: FormulaId, out: &mut Vec<FormulaId>| {
        let h = wb.model.hot(g);
        if h.dirty && !h.on_stack && h.circular_pass != pass && g != fid && !out_of_bound(wb, g) {
            out.push(g);
        }
    };
    for p in &wb.model.formula(fid).precedents {
        match p {
            Prec::Cell(s, r, c) => {
                let Some(sh) = wb.model.sheet(*s) else {
                    continue;
                };
                match sh.cells.get(*r, *c) {
                    Some(Entry::Formula(g)) => consider(*g, out),
                    Some(Entry::Const(_)) => {}
                    None => {
                        if let Some(g) = sh.spills.owner_of(*r, *c) {
                            consider(g, out);
                        }
                    }
                }
            }
            Prec::Range(s, rect) => {
                let Some(sh) = wb.model.sheet(*s) else {
                    continue;
                };

                sh.dirty.in_rect_while(rect, |r, c| {
                    if let Some(Entry::Formula(g)) = sh.cells.get(r, c) {
                        consider(*g, out);
                    }
                    out.len() <= limit
                });
                if out.len() > limit {
                    return;
                }
                for (g, _) in sh.spills.intersecting(rect) {
                    consider(g, out);
                }
            }
            Prec::Name(_) => {}
        }

        if limit == 0 && !out.is_empty() {
            return;
        }
    }
}

fn first_in_range(wb: crate::host::BookRef<'_>, fid: FormulaId, g: FormulaId) -> FormulaId {
    if !wb.model.settings.multi_threaded {
        return g;
    }
    let a = wb.model.formula(g).addr;
    let pass = wb.calc.state.pass;
    let mut best = g;
    for p in &wb.model.formula(fid).precedents {
        let Prec::Range(s, rect) = p else { continue };
        if *s != a.sheet || !rect.contains(a.row, a.col) {
            continue;
        }
        let Some(sh) = wb.model.sheet(*s) else {
            continue;
        };
        sh.dirty.in_rect(rect, |r, c| {
            if let Some(Entry::Formula(h)) = sh.cells.get(r, c) {
                let st = wb.model.hot(*h);
                if *h != fid
                    && st.dirty
                    && !st.on_stack
                    && !st.active
                    && st.circular_pass != pass
                    && st.seq < wb.model.hot(best).seq
                {
                    best = *h;
                }
            }
        });
    }
    best
}

pub fn first_dirty_in_areas(
    wb: crate::host::BookRef<'_>,
    caller: Option<FormulaId>,
    g: FormulaId,
    areas: &[xlcalc_fnlib::types::Area],
) -> FormulaId {
    let pass = wb.calc.state.pass;
    let mut best = g;
    for a in areas {
        let Some(sh) = wb.model.sheet(a.sheet) else {
            continue;
        };
        sh.dirty.in_rect(&a.rect, |r, c| {
            if let Some(Entry::Formula(h)) = sh.cells.get(r, c) {
                let st = wb.model.hot(*h);
                if Some(*h) != caller
                    && st.dirty
                    && !st.on_stack
                    && !st.active
                    && st.circular_pass != pass
                    && st.seq < wb.model.hot(best).seq
                {
                    best = *h;
                }
            }
        });
    }
    best
}

fn wait_for(wb: &mut BookMut<'_>, f: FormulaId, g: FormulaId) {
    let pass = wb.calc.state.pass;
    let w = &mut wb.calc.state.waited;
    if w.len() <= f as usize {
        w.resize(f as usize + 1, (u32::MAX, 0));
    }
    w[f as usize] = (pass, g);
}

fn waited_in_pass(wb: crate::host::BookRef<'_>, f: FormulaId) -> Option<FormulaId> {
    match wb.calc.state.waited.get(f as usize) {
        Some(&(p_pass, p)) if p_pass == wb.calc.state.pass => Some(p),
        _ => None,
    }
}

fn settle_waited(wb: &mut BookMut<'_>, top: FormulaId) {
    let pass = wb.calc.state.pass;
    if let Some(p) = waited_in_pass(wb.book(), top) {
        if !wb.calc.state.deferred_waits.1.is_empty() {
            apply_deferred_wait(wb, p);
        }
        move_waited(wb, top, p);
        if wb.model.settings.multi_threaded
            && !crate::host::calls_host(wb.book(), &wb.model.formula(top).formula)
        {
            wb.calc.state.unseen.set_late(top, pass);
        }
    }
}

fn move_waited(wb: &mut BookMut<'_>, top: FormulaId, p: FormulaId) {
    if wb.model.hot(p).seq > wb.model.hot(top).seq
        && !wb.model.settings.multi_threaded
        && crate::host::calls_host(wb.book(), &wb.model.formula(top).formula)
        && !crate::host::calls_host(wb.book(), &wb.model.formula(p).formula)
    {
        wb.chain_before(p, top);
    } else {
        wb.chain_after(top, p);
    }
}

fn calc_root_collect(wb: &mut BookMut<'_>, root: FormulaId, report: &mut RecalcReport) {
    let lane = if wb.calc.options.legacy_sched {
        None
    } else if let Some(v) = wb.calc.state.pre.take(root, &wb.calc.state.rng) {
        Some((v, false))
    } else {
        let r = crate::calc_fast::try_eval_branchy(wb.book(), root);
        wb.calc.stats.fast_hits += r.is_some() as u64;
        r.or_else(|| volatile_root(wb, root).map(|v| (v, false)))
    };
    calc_root_lane(wb, root, report, lane);
}

pub(crate) fn volatile_root(wb: &mut BookMut<'_>, fid: FormulaId) -> Option<Value> {
    if !wb.model.formula(fid).formula.volatile || wb.calc.options.no_seq_volatile {
        return None;
    }
    let mut pre = std::mem::take(&mut wb.calc.state.scratch.pre);
    pre.clear();
    dirty_precedents_limited(wb.book(), fid, &mut pre, 0);
    let clean = pre.is_empty();
    wb.calc.state.scratch.pre = pre;
    if !clean {
        return None;
    }
    let v = crate::calc_fast::try_eval_seq_volatile(wb.book(), fid)?;
    wb.calc.stats.seq_volatile += 1;
    Some(v)
}

pub(crate) enum PlainRoot {
    Done,

    Lane(Option<(Value, bool)>),

    Declined,
}

pub(crate) fn plain_root(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    prev: Option<FormulaId>,
    report: &mut RecalcReport,
) -> PlainRoot {
    let addr = {
        let st = &wb.calc.state;
        let f = wb.model.formula(fid);
        let fh = wb.model.hot(fid);
        if fh.on_stack
            || f.stored == 0
            || f.spill.is_some()
            || f.array.is_some()
            || f.partial.is_some()
            || fh.spill_src
            || matches!(f.value, Value::Array(_))
            || st.pre.any_live()
            || !st.stuck_members.is_empty()
            || !st.host_volatile.is_empty()
            || waited_in_pass(wb.book(), fid).is_some()
            || wb
                .model
                .sheet(f.addr.sheet)
                .is_none_or(|sh| sh.spills.holds(fid))
            || crate::eval::refs::is_huge_missing_root(wb.book(), fid)
        {
            return PlainRoot::Declined;
        }
        f.addr
    };
    let r = match prev.and_then(|p| forward_prev(wb.book(), fid, p)) {
        Some((v, hit)) => {
            wb.calc.stats.forwarded += u64::from(hit);
            Some(v)
        }
        None => crate::calc_fast::try_eval_branchy(wb.book(), fid),
    };
    wb.calc.stats.fast_hits += r.is_some() as u64;
    let r = r.or_else(|| volatile_root(wb, fid).map(|v| (v, false)));
    let v = match r {
        Some((v, false)) if !matches!(v, Value::Array(_)) => v,
        r => return PlainRoot::Lane(r),
    };
    report.evaluated(addr.sheet);
    wb.calc.state.read_spill = false;
    let same = matches!((&wb.model.formula(fid).value, &v),
        (Value::Number(o), Value::Number(n)) if o.to_bits() == n.to_bits());
    if same {
        complete_unchanged(wb, fid);
    } else {
        write_scalar(wb, fid, addr, v, report);
    }
    wb.model.hot_mut(fid).active = false;
    wb.calc.stats.plain_roots += 1;
    PlainRoot::Done
}

#[inline(never)]
fn forward_prev(
    wb: crate::host::BookRef<'_>,
    fid: FormulaId,
    prev: FormulaId,
) -> Option<((Value, bool), bool)> {
    use xlcalc_parser::ast::BinOp;
    let f = wb.model.formula(fid);

    if crate::calc_fast::tree_shape(&f.formula) & crate::calc_fast::SHAPE_FORWARD == 0 {
        return None;
    }
    let p = wb.model.formula(prev);
    let ph = wb.model.hot(prev);
    let host = f.addr;
    if prev == fid
        || ph.dirty
        || ph.spill_src
        || p.spill.is_some()
        || p.array.is_some()
        || p.addr.sheet != host.sheet
    {
        return None;
    }
    let Value::Number(pv) = p.value else {
        return None;
    };
    let mut fw = Forward {
        wb,
        top: fid,
        host,
        prev_fid: prev,
        prev: (p.addr.row, p.addr.col),
        pv,
        hit: false,
    };
    let v = match f.formula.root.unwrap_ws() {
        Node::Binary(op @ (BinOp::Add | BinOp::Sub), a, b) => {
            let (x, y) = (fw.num(a)?, fw.num(b)?);
            crate::eval::ops::num_binary(*op, x, y, true)
        }
        r => Value::Number(fw.num(r)?),
    };
    wb.model.sheet(host.sheet).filter(|s| !s.kind.is_macro())?;
    debug_assert!(f.array.is_none());
    Some(((v, false), fw.hit))
}

struct Forward<'a> {
    wb: crate::host::BookRef<'a>,
    top: FormulaId,
    host: CellAddr,

    prev_fid: FormulaId,
    prev: (u32, u32),
    pv: f64,

    hit: bool,
}

impl Forward<'_> {
    fn num(&mut self, n: &Node) -> Option<f64> {
        use xlcalc_parser::ast::{BinOp, UnaryOp};
        match n {
            Node::Ws { node, .. } | Node::Paren(node) => self.num(node),
            Node::Lit(Value::Number(x)) => Some(*x),
            Node::Ref(sheet, cref) => {
                if let (SheetRef::Current | SheetRef::Own, CRef::Cell { row, col }) = (sheet, cref)
                {
                    let r = row.resolve(self.host.row, MAX_ROWS, false)?;
                    let c = col.resolve(self.host.col, MAX_COLS, false)?;
                    if (r, c) == self.prev {
                        debug_assert!(matches!(
                            self.wb.model.sheet(self.host.sheet).and_then(|s| s.cells.get(r, c)),
                            Some(Entry::Formula(g)) if *g == self.prev_fid
                        ));
                        self.hit = true;
                        return Some(self.pv);
                    }
                }
                let v = crate::calc_fast::read_cell(self.wb, self.top, self.host, sheet, cref)?;
                Some(v.unwrap_or(0.0))
            }
            Node::Unary(UnaryOp::Neg, x) => Some(xlcalc_core::number::normalize(-self.num(x)?)),
            Node::Unary(UnaryOp::Plus, x) => self.num(x),
            Node::Binary(
                op @ (BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Pow),
                a,
                b,
            ) => {
                let (x, y) = (self.num(a)?, self.num(b)?);
                match crate::eval::ops::num_binary(*op, x, y, false) {
                    Value::Number(v) => Some(v),
                    _ => None,
                }
            }
            _ => None,
        }
    }
}

fn calc_root_lane(
    wb: &mut BookMut<'_>,
    root: FormulaId,
    report: &mut RecalcReport,
    lane: Option<(Value, bool)>,
) {
    let lane_none = lane.is_none() && !wb.calc.options.legacy_sched;
    if let Some((v, false)) = lane {
        report.evaluated(wb.model.formula(root).addr.sheet);
        note_host_volatile(wb, root, None);
        wb.calc.state.read_spill = false;
        store_result(wb, root, v, report);
        settle_waited(wb, root);
        let h = wb.model.hot_mut(root);
        h.on_stack = false;
        h.active = false;
        return;
    }
    let mut stack = std::mem::take(&mut wb.calc.state.scratch.stack);
    stack.clear();
    stack.push((root, false));
    wb.model.hot_mut(root).on_stack = true;
    let mut pre = std::mem::take(&mut wb.calc.state.scratch.pre);

    let mut poisoned: rustc_hash::FxHashMap<FormulaId, FormulaId> = Default::default();
    while let Some(&(top, prechecked)) = stack.last() {
        let mut optimistic: Option<Value> = None;
        let mut tried_none = false;
        if !wb.model.hot(top).dirty {
            let h = wb.model.hot_mut(top);
            h.on_stack = false;
            h.active = false;
            stack.pop();
            continue;
        }
        if !prechecked {
            stack.last_mut().unwrap().1 = true;

            if top == root && !wb.calc.options.legacy_sched {
                tried_none = lane_none;
            } else if !wb.calc.options.legacy_sched {
                if let Some(v) = wb.calc.state.pre.take(top, &wb.calc.state.rng) {
                    optimistic = Some(v);
                } else {
                    let r = crate::calc_fast::try_eval_branchy(wb.book(), top);
                    wb.calc.stats.fast_hits += r.is_some() as u64;
                    match r {
                        Some((v, false)) => optimistic = Some(v),
                        Some(_) => {}
                        None => tried_none = true,
                    }
                }
            }
            pre.clear();
            if optimistic.is_none()
                && !crate::host::calls_host(wb.book(), &wb.model.formula(top).formula)
            {
                dirty_precedents(wb.book(), top, &mut pre);
            }
            if let Some(&last) = pre.last() {
                wait_for(wb, top, last);

                for &g in pre.iter().rev() {
                    if poisoned
                        .get(&g)
                        .is_some_and(|&c| live(wb.book(), c) && wb.model.hot(c).active)
                    {
                        continue;
                    }
                    if !wb.model.hot(g).on_stack {
                        wb.model.hot_mut(g).on_stack = true;
                        stack.push((g, false));
                    }
                }
                continue;
            }
        }
        let partial_ok = !wb.model.settings.iteration;
        let (mut fast_hits, mut seq_hits) = (0u64, 0u64);
        let fast = optimistic.or_else(|| {
            if tried_none {
                None
            } else {
                let r = crate::calc_fast::try_eval(wb.book(), top);
                fast_hits += r.is_some() as u64;
                r
            }
            .or_else(|| {
                let r = crate::calc_fast::try_eval_seq_volatile(wb.book(), top);
                seq_hits += r.is_some() as u64;
                r
            })
            .or_else(|| crate::calc_fast::try_rand(wb.book(), top))
        });
        wb.calc.stats.fast_hits += fast_hits;
        wb.calc.stats.seq_volatile += seq_hits;
        let mut tally = CalcStats::default();
        let (mut value, mut interrupt, mut observed, mut sources) = if let Some(v) = fast {
            (v, None, crate::eval::Observed::default(), Vec::new())
        } else {
            let f = wb.model.formula(top);
            let mut ctx = EvalCtx::for_formula(&*wb, f.addr, top);
            ctx.own = f.array.map(|_| top);
            ctx.allow_partial = partial_ok;
            let v = eval_formula(&mut ctx, &f.formula.root);
            tally = ctx.tally.take();
            (v, ctx.interrupt, ctx.observed, ctx.circ_sources)
        };
        wb.calc.stats.add(&tally);
        report.evaluated(wb.model.formula(top).addr.sheet);

        if interrupt.is_none() && observed.read_own {
            match crate::cse_eval::settle_array(wb, top, report) {
                Some((v, s, host_volatile)) => {
                    observed.host_volatile = host_volatile;
                    observed.partial = v.contains_circ();
                    if observed.partial && !partial_ok {
                        interrupt = Some(Interrupt::Cycle(top));
                    }
                    value = v;
                    sources = s;
                }
                None => interrupt = Some(Interrupt::Cycle(top)),
            }
        }

        if let Some(c) = observed.active_cse {
            if wb.model.hot(c).active && force_partial(wb, &mut stack, top, c, report) {
                continue;
            }
        }
        if observed.partial && interrupt.is_none() {
            note_host_volatile(wb, top, observed.host_volatile);
            if store_partial(wb, top, value, sources, report) {
                let h = wb.model.hot_mut(top);
                h.on_stack = false;
                h.active = false;
                stack.pop();
            } else if !force_on_stack(wb, &mut stack, report) {
                abandon_circular(wb, &mut stack);
            }
            continue;
        }
        match interrupt {
            None => {
                wb.calc.state.read_spill = observed.read_spill && !observed.spill_masked;
                note_host_volatile(wb, top, observed.host_volatile);
                store_result(wb, top, value, report);
                if observed.read_dirty {
                    wb.calc.state.bound_stale.push(top);
                }
                settle_waited(wb, top);
                let h = wb.model.hot_mut(top);
                h.on_stack = false;
                h.active = false;
                stack.pop();
            }
            Some(Interrupt::Pending(g)) => {
                let g = if wb.model.hot(g).on_stack {
                    g
                } else {
                    first_in_range(wb.book(), top, g)
                };
                wait_for(wb, top, g);
                if wb.model.hot(g).active || stack.len() > 1_000_000 {
                    abandon_circular(wb, &mut stack);
                    continue;
                }
                wb.model.hot_mut(top).active = true;
                if wb.model.hot(g).on_stack {
                    let i = stack.iter().rposition(|(s, _)| *s == g).unwrap();
                    let e = stack.remove(i);
                    stack.push(e);
                } else {
                    wb.model.hot_mut(g).on_stack = true;
                    stack.push((g, false));
                }
            }
            Some(Interrupt::Cycle(c)) => {
                if wb.model.hot(c).active
                    && wb.model.formula(c).array.is_none()
                    && observed.active_cse.is_none()
                {
                    poisoned.insert(top, c);
                }
                if cancel_speculation(wb, &mut stack, c, &mut poisoned) {
                    continue;
                }

                let waiting = {
                    let f = wb.model.formula(c);
                    let fh = wb.model.hot(c);
                    !fh.active
                        && fh.circular_pass != wb.calc.state.pass
                        && f.partial
                            .as_deref()
                            .is_some_and(|p| p.pass == wb.calc.state.pass)
                };
                if waiting {
                    if let Some(g) = partial_to_retry(wb.book()) {
                        wb.model.hot_mut(top).active = true;
                        wb.model.hot_mut(g).on_stack = true;
                        stack.push((g, false));
                        continue;
                    }
                }

                let len = stack.len();
                let below = (len >= 2).then(|| stack[len - 2].0);
                if partial_ok && force_on_stack(wb, &mut stack, report) {
                    let reader_alone = below.is_some_and(|b| {
                        stack.len() + 1 == len
                            && stack.last().map(|s| s.0) == Some(top)
                            && !wb.model.hot(b).on_stack
                    });
                    if reader_alone && reader_deferred(wb.book(), &stack, c, below.unwrap()) {
                        wait_for(wb, top, c);
                        wb.chain_after(top, c);
                        stack.pop();
                        let h = wb.model.hot_mut(top);
                        h.on_stack = false;
                        h.active = false;
                        wb.calc.state.dirty_list.push(top);
                    }
                    continue;
                }
                abandon_circular(wb, &mut stack);
            }
        }
    }
    wb.calc.state.scratch.stack = stack;
    wb.calc.state.scratch.pre = pre;
}

fn cancel_speculation(
    wb: &mut BookMut<'_>,
    stack: &mut Vec<(FormulaId, bool)>,
    read: FormulaId,
    poisoned: &mut rustc_hash::FxHashMap<FormulaId, FormulaId>,
) -> bool {
    if !wb.model.hot(read).active {
        return false;
    }
    let Some(j) = stack.iter().rposition(|(s, _)| *s == read) else {
        return false;
    };
    let top = stack.len() - 1;
    let Some(k) = (j + 1..top)
        .rev()
        .find(|&k| !wb.model.hot(stack[k].0).active)
    else {
        return false;
    };

    for &(g, _) in stack[k + 1..].iter().rev() {
        if !wb.model.hot(g).active && g != stack[top].0 {
            break;
        }
        poisoned.insert(g, read);
    }
    for (g, _) in stack.drain(k + 1..) {
        let h = wb.model.hot_mut(g);
        h.on_stack = false;
        h.active = false;
    }
    true
}

fn abandon_circular(wb: &mut BookMut<'_>, stack: &mut Vec<(FormulaId, bool)>) {
    let pass = wb.calc.state.pass;
    let (f, _) = stack.pop().unwrap();
    wb.set_dirty(f, true);
    {
        let mut cell = wb.model.formula_mut_quiet(f);
        let (cell, hot) = cell.parts();
        cell.partial = None;
        hot.on_stack = false;
        hot.active = false;
        hot.circular_pass = pass;
    }
    wb.calc.state.circular.insert(f);

    if !wb.model.settings.multi_threaded {
        if let Some(p) = waited_in_pass(wb.book(), f) {
            wb.chain_after(f, p);
        }
    }

    note_circular(wb, f);
}

const PARTIAL_TRIES: u8 = 16;

fn live(wb: crate::host::BookRef<'_>, s: FormulaId) -> bool {
    wb.model
        .formulas
        .get(s as usize)
        .is_some_and(|c| c.is_some())
}

fn partial_waits(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    let pass = wb.calc.state.pass;
    let Some(p) = wb.model.formula(fid).partial.as_deref() else {
        return false;
    };
    p.sources.iter().any(|&s| {
        live(wb, s) && {
            let g = wb.model.formula(s);
            let gh = wb.model.hot(s);
            gh.on_stack
                || g.partial
                    .as_deref()
                    .is_some_and(|q| q.pass == pass && gh.circular_pass != pass && gh.dirty)
        }
    })
}

pub fn partial_retry(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    let f = wb.model.formula(fid);
    let Some(p) = f.partial.as_deref() else {
        return false;
    };
    p.sources
        .iter()
        .any(|&s| live(wb, s) && wb.model.formula(s).stored > f.stored)
}

fn store_partial(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    value: Value,
    sources: Vec<FormulaId>,
    report: &mut RecalcReport,
) -> bool {
    let Some((rows, cols)) = wb.model.formula(fid).array else {
        return false;
    };
    let pass = wb.calc.state.pass;
    let new = crate::cse_eval::lift_to_block_circ(value, rows, cols);
    let old = crate::cse_eval::lift_to_block(wb.model.formula(fid).value.clone(), rows, cols);
    let (Value::Array(new), Value::Array(old)) = (new, old) else {
        return false;
    };
    let mask: Vec<bool> = new
        .data
        .iter()
        .map(|v| matches!(v, Value::Error(XlError::CIRC)))
        .collect();
    if mask.iter().all(|&m| m) {
        return false;
    }
    let data = new
        .data
        .iter()
        .zip(old.data.iter())
        .map(|(n, o)| match n {
            Value::Error(XlError::CIRC) => match o {
                Value::Blank | Value::Error(XlError::CIRC) => Value::Number(0.0),
                o => o.clone(),
            },
            n => n.clone(),
        })
        .collect();
    let tries = wb
        .model
        .formula(fid)
        .partial
        .as_deref()
        .filter(|p| p.pass == pass)
        .map_or(0, |p| p.tries)
        .saturating_add(1);
    store_result(wb, fid, Array::new(rows, cols, data).into_value(), report);
    wb.set_dirty(fid, true);
    let mut sources = sources;
    sources.retain(|&s| s != fid);
    sources.sort_unstable();
    sources.dedup();
    wb.model.formula_mut_quiet(fid).partial = Some(Box::new(xlcalc_model::workbook::PartialCirc {
        pass,
        mask,
        sources,
        tries,
    }));
    if tries >= PARTIAL_TRIES || !partial_waits(wb.book(), fid) {
        wb.model.hot_mut(fid).circular_pass = pass;
        wb.calc.state.circular.insert(fid);
        note_circular(wb, fid);
    } else {
        wb.calc.state.dirty_list.push(fid);
        wb.calc.state.partials.push(fid);
    }
    true
}

fn partial_to_retry(wb: crate::host::BookRef<'_>) -> Option<FormulaId> {
    let pass = wb.calc.state.pass;
    wb.calc.state.partials.iter().copied().find(|&g| {
        live(wb, g) && {
            let f = wb.model.formula(g);
            let fh = wb.model.hot(g);
            fh.dirty
                && !fh.on_stack
                && fh.circular_pass != pass
                && f.partial.as_deref().is_some_and(|p| p.pass == pass)
                && partial_retry(wb, g)
        }
    })
}

fn force_partial(
    wb: &mut BookMut<'_>,
    stack: &mut Vec<(FormulaId, bool)>,
    reader: FormulaId,
    block: FormulaId,
    report: &mut RecalcReport,
) -> bool {
    let tried = wb
        .model
        .formula(block)
        .partial
        .as_deref()
        .is_some_and(|p| p.pass == wb.calc.state.pass && p.tries >= PARTIAL_TRIES);
    let Some(j) = stack.iter().rposition(|(s, _)| *s == block) else {
        return false;
    };
    if tried {
        return false;
    }
    let was_active = wb.model.hot(reader).active;
    wb.model.hot_mut(reader).active = true;
    let (value, interrupt, observed, sources) = {
        let f = wb.model.formula(block);
        let mut ctx = EvalCtx::new(&*wb, f.addr);
        ctx.own = Some(block);
        ctx.allow_partial = true;
        ctx.forced_partial = true;
        let v = eval_formula(&mut ctx, &f.formula.root);
        (v, ctx.interrupt, ctx.observed, ctx.circ_sources)
    };
    report.evaluated(wb.model.formula(block).addr.sheet);
    let fail = |wb: &mut BookMut<'_>| {
        wb.model.hot_mut(reader).active = was_active;
        false
    };
    if interrupt.is_some() || observed.read_own {
        return fail(wb);
    }
    note_host_volatile(wb, block, observed.host_volatile);
    if observed.partial {
        let h = wb.model.hot_mut(block);
        h.on_stack = false;
        h.active = false;
        if !store_partial(wb, block, value, sources, report) {
            let h = wb.model.hot_mut(block);
            h.on_stack = true;
            h.active = true;
            return fail(wb);
        }
    } else {
        wb.calc.state.read_spill = observed.read_spill && !observed.spill_masked;
        store_result(wb, block, value, report);
        let h = wb.model.hot_mut(block);
        h.on_stack = false;
        h.active = false;
    }
    stack.remove(j);
    true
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

fn reads_areas(wb: crate::host::BookRef<'_>, fid: FormulaId, areas: &[(SheetId, Rect)]) -> bool {
    wb.model.formula(fid).precedents.iter().any(|p| match p {
        Prec::Cell(sh, row, col) => areas.iter().any(|(t, a)| t == sh && a.contains(*row, *col)),
        Prec::Range(sh, rect) => areas.iter().any(|(t, a)| t == sh && a.intersects(rect)),
        Prec::Name(_) => true,
    })
}

fn reader_deferred(
    wb: crate::host::BookRef<'_>,
    stack: &[(FormulaId, bool)],
    closed: FormulaId,
    block: FormulaId,
) -> bool {
    let Some((&(reader, _), rest)) = stack.split_last() else {
        return false;
    };
    let mut waited = vec![formula_area(wb, reader)];
    let b = wb.model.formula(block);
    let partial = b
        .partial
        .as_deref()
        .filter(|p| p.pass == wb.calc.state.pass);
    if let (Some((_, cols)), Some(p)) = (b.array, partial) {
        for (i, _) in p.mask.iter().enumerate().filter(|(_, m)| **m) {
            let (row, col) = (b.addr.row + i as u32 / cols, b.addr.col + i as u32 % cols);
            waited.push((b.addr.sheet, Rect::cell(row, col)));
        }
    }
    if rest.iter().any(|&(g, _)| reads_areas(wb, g, &waited)) {
        return false;
    }
    let Some(k) = rest.iter().position(|&(g, _)| g == closed) else {
        return false;
    };
    let lower: Vec<(SheetId, Rect)> = rest[..k]
        .iter()
        .map(|&(g, _)| formula_area(wb, g))
        .collect();
    !reads_areas(wb, reader, &lower)
}

fn force_on_stack(
    wb: &mut BookMut<'_>,
    stack: &mut Vec<(FormulaId, bool)>,
    report: &mut RecalcReport,
) -> bool {
    let Some(&(reader, _)) = stack.last() else {
        return false;
    };
    let blocks: Vec<FormulaId> = stack[..stack.len() - 1]
        .iter()
        .rev()
        .map(|&(g, _)| g)
        .filter(|&g| {
            let f = wb.model.formula(g);
            let fh = wb.model.hot(g);
            fh.active && f.array.is_some()
        })
        .collect();
    blocks
        .into_iter()
        .any(|g| force_partial(wb, stack, reader, g, report))
}

fn iterate(wb: &mut BookMut<'_>, mut members: Vec<FormulaId>, report: &mut RecalcReport) {
    let mut by_name: Vec<(SheetId, &str)> = wb
        .model
        .sheets
        .iter()
        .map(|s| (s.id, s.name.as_str()))
        .collect();
    by_name.sort_by(|a, b| xlcalc_core::text::compare_ci(a.1, b.1).then(a.0 .0.cmp(&b.0 .0)));
    let rank: rustc_hash::FxHashMap<SheetId, usize> =
        by_name.iter().enumerate().map(|(i, s)| (s.0, i)).collect();
    members.sort_unstable_by_key(|&f| {
        let a = wb.model.formula(f).addr;
        (
            rank.get(&a.sheet).copied().unwrap_or(usize::MAX),
            a.row,
            a.col,
        )
    });

    if wb.model.settings.multi_threaded {
        for w in members.windows(2) {
            wb.chain_after(w[1], w[0]);
        }
    }
    let max_iter = wb.model.settings.max_iterations.max(1);
    let max_change = wb.model.settings.max_change;
    for _ in 0..max_iter {
        let mut delta = 0.0f64;
        for &fid in &members {
            let old = wb.model.formula(fid).value.clone();
            let (value, host_volatile) = {
                let f = wb.model.formula(fid);
                let mut ctx = EvalCtx::with_mode(&*wb, f.addr, ReadMode::Iterative);
                let v = eval_formula(&mut ctx, &f.formula.root);
                (v, ctx.observed.host_volatile)
            };
            report.evaluated(wb.model.formula(fid).addr.sheet);
            note_host_volatile(wb, fid, host_volatile);
            delta = delta.max(value_change(&old, &value));
            store_result(wb, fid, value, report);
        }
        if delta < max_change {
            break;
        }
    }
    for &fid in &members {
        wb.calc.state.circular.insert(fid);
    }
}

pub fn stuck_active(wb: crate::host::BookRef<'_>) -> bool {
    wb.calc.state.stuck_huge.iter().any(|&g| {
        wb.model
            .formulas
            .get(g as usize)
            .is_some_and(|f| f.is_some())
            && crate::eval::refs::is_huge_missing_root(wb, g)
    })
}

fn reads_stuck(wb: crate::host::BookRef<'_>, fid: FormulaId, seen: &mut Vec<FormulaId>) -> bool {
    if seen.contains(&fid) {
        return false;
    }
    seen.push(fid);
    for p in &wb.model.formula(fid).precedents {
        match p {
            xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => {
                if let Some(g) = wb.model.formula_at(CellAddr::new(*s, *r, *c)) {
                    if wb.calc.state.stuck_huge.contains(&g) || reads_stuck(wb, g, seen) {
                        return true;
                    }
                }
            }
            xlcalc_model::workbook::precs::Prec::Range(s, rect) => {
                let in_rect = |g: &FormulaId| {
                    let a = wb.model.formula(*g).addr;
                    a.sheet == *s && rect.contains(a.row, a.col)
                };
                if wb.calc.state.stuck_huge.iter().any(in_rect) {
                    return true;
                }
            }
            xlcalc_model::workbook::precs::Prec::Name(_) => {}
        }
    }
    false
}

fn store_unchanged(wb: &mut BookMut<'_>, fid: FormulaId, value: &Value) -> bool {
    let Value::Number(n) = value else {
        return false;
    };
    {
        let f = wb.model.formula(fid);
        let same = matches!(&f.value, Value::Number(o) if o.to_bits() == n.to_bits());
        if !same
            || f.stored == 0
            || f.spill.is_some()
            || f.array.is_some()
            || f.partial.is_some()
            || wb.calc.state.read_spill
            || !wb.calc.state.stuck_members.is_empty()
            || wb.model.precision_as_displayed()
        {
            return false;
        }
    }
    if crate::eval::refs::is_huge_missing_root(wb.book(), fid) {
        return false;
    }
    complete_unchanged(wb, fid);
    true
}

fn complete_unchanged(wb: &mut BookMut<'_>, fid: FormulaId) {
    let h = wb.model.hot_mut(fid);
    h.spill_kept = false;
    h.member_retry = false;
    let was_src = std::mem::replace(&mut h.spill_src, false);
    if was_src {
        wb.model.note_formula_value(fid);
    }
    wb.calc.state.stores += 1;
    let stores = wb.calc.state.stores;
    wb.model.formula_value_mut(fid).set_stored(stores);
    wb.set_dirty(fid, false);
}

fn store_plain(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    value: Value,
    report: &mut RecalcReport,
) -> Result<(), Value> {
    if wb.calc.options.no_plain_store || matches!(value, Value::Array(_)) {
        return Err(value);
    }
    if store_unchanged(wb, fid, &value) {
        return Ok(());
    }
    store_scalar(wb, fid, value, report)
}

fn store_scalar(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    value: Value,
    report: &mut RecalcReport,
) -> Result<(), Value> {
    let addr = {
        let f = wb.model.formula(fid);
        let fh = wb.model.hot(fid);
        if f.stored == 0
            || f.spill.is_some()
            || f.array.is_some()
            || f.partial.is_some()
            || fh.spill_src
            || matches!(f.value, Value::Array(_))
            || wb.calc.state.read_spill
            || !wb.calc.state.stuck_members.is_empty()
            || wb.model.precision_as_displayed()
        {
            return Err(value);
        }
        f.addr
    };
    if wb
        .model
        .sheet(addr.sheet)
        .is_none_or(|sh| sh.spills.holds(fid))
        || crate::eval::refs::is_huge_missing_root(wb.book(), fid)
    {
        return Err(value);
    }
    write_scalar(wb, fid, addr, value, report);
    Ok(())
}

fn write_scalar(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    addr: CellAddr,
    value: Value,
    report: &mut RecalcReport,
) {
    debug_assert!(
        !value.contains_circ(),
        "an internal circular placeholder reached a cell"
    );
    let changed = {
        let mut f = wb.model.formula_value_mut(fid);
        let old = f.value();
        let changed = match (&*old, &value) {
            (Value::Text(a), Value::Text(b)) => !(std::sync::Arc::ptr_eq(a, b) || a == b),
            (old, new) => !old.same_as(new),
        };
        if changed {
            *old = value;
        }
        let fh = f.hot();
        fh.spill_kept = false;
        fh.member_retry = false;
        changed
    };
    if changed {
        wb.model.note_formula_value(fid);
    }
    wb.calc.state.stores += 1;
    let stores = wb.calc.state.stores;
    wb.model.formula_value_mut(fid).set_stored(stores);
    wb.set_dirty(fid, false);
    wb.calc.stats.plain_stores += 1;

    let sh = wb.model.sheet_mut(addr.sheet).unwrap();
    sh.spills.note_rows(sh.cells.sticky_bounds().map(|b| b.r1));
    if changed {
        report.changed.push(addr);
    }
}

pub fn store_result(wb: &mut BookMut<'_>, fid: FormulaId, value: Value, report: &mut RecalcReport) {
    let same_hint = wb.calc.state.same_hint.take();
    let fast = !wb.calc.options.no_fast_spill_store;
    let value = match store_plain(wb, fid, value, report) {
        Ok(()) => return,
        Err(v) => v,
    };
    let shape_of = |v: &Value| match v {
        Value::Array(a) => (a.rows, a.cols),
        _ => (1, 1),
    };
    let (addr, old_spill, first_store, old_shape) = {
        let f = wb.model.formula(fid);
        (f.addr, f.spill, f.stored == 0, shape_of(&f.value))
    };
    let new_shape = shape_of(&value);
    let (value, stuck_now) = if crate::eval::refs::is_huge_missing_root(wb.book(), fid) {
        (Value::Number(0.0), true)
    } else {
        (value, false)
    };

    let value = if !stuck_now
        && wb.calc.state.stuck_members.contains(&fid)
        && stuck_active(wb.book())
        && reads_stuck(wb.book(), fid, &mut Vec::new())
    {
        Value::Number(0.0)
    } else {
        value
    };
    if stuck_now {
        wb.calc.state.stuck_pending = true;
        wb.calc.state.bulk_stuck |= wb.calc.state.bulk;
        if !wb.calc.state.stuck_huge.contains(&fid) {
            wb.calc.state.stuck_huge.push(fid);
        }
    }
    let value = if wb.model.precision_as_displayed() {
        wb.model.precision_result(addr, value)
    } else {
        value
    };
    let read_spill = std::mem::take(&mut wb.calc.state.read_spill);
    let mut new_spill = None;
    let mut blocked = None;

    let block = wb.model.array_block(fid);
    let stored = match value {
        v if block.is_some() => {
            let b = block.unwrap();
            new_spill = (!b.is_cell()).then_some(b);
            crate::cse_eval::lift_to_block(v, b.rows(), b.cols())
        }

        Value::Array(a) if wb.model.cold(fid).legacy_entry => a.data[0].clone(),
        Value::Array(a) if a.rows > 1 || a.cols > 1 => {
            let r1 = addr.row as u64 + a.rows as u64 - 1;
            let c1 = addr.col as u64 + a.cols as u64 - 1;
            if (r1 >= MAX_ROWS as u64 || c1 >= MAX_COLS as u64)
                && wb.calc.state.stuck_members.contains(&fid)
                && stuck_active(wb.book())
            {
                Value::Number(0.0)
            } else if r1 >= MAX_ROWS as u64 || c1 >= MAX_COLS as u64 {
                blocked = Some(Rect::new(addr.row, addr.col, MAX_ROWS - 1, MAX_COLS - 1));
                Value::Error(XlError::SPILL)
            } else {
                let want = Rect::new(addr.row, addr.col, r1 as u32, c1 as u32);
                let sh = wb.model.sheet(addr.sheet).unwrap();

                let in_table = wb
                    .model
                    .tables
                    .iter()
                    .any(|t| t.contains(addr.sheet, addr.row, addr.col));
                let occupied = in_table
                    || wb.model.merge_intersects(addr.sheet, &want)
                    || sh.cells.any_in(want, Some((addr.row, addr.col)))
                    || if fast {
                        if sh.spills.alone(fid, &want) {
                            wb.calc.stats.spill_alone += 1;
                            false
                        } else {
                            sh.spills.any_intersecting_except(&want, fid)
                        }
                    } else {
                        sh.spills.intersecting(&want).iter().any(|(g, _)| *g != fid)
                    };
                if occupied && wb.calc.state.stuck_members.contains(&fid) && stuck_active(wb.book())
                {
                    Value::Number(0.0)
                } else if wb.calc.state.stuck_members.contains(&fid) && stuck_active(wb.book()) {
                    a.data[0].clone()
                } else if occupied {
                    blocked = Some(want);
                    Value::Error(XlError::SPILL)
                } else {
                    new_spill = Some(want);
                    Value::Array(a)
                }
            }
        }
        Value::Array(a) => a.data[0].clone(),
        v => v,
    };

    let same_hint = same_hint
        .filter(|_| block.is_none() && new_spill.is_some() && !wb.model.precision_as_displayed());
    let changed = {
        let f = wb.model.formula(fid);
        let same = match same_hint {
            Some(same) => {
                debug_assert_eq!(same, f.value.same_as(&stored), "the worker's comparison");
                wb.calc.stats.spill_same_hints += 1;
                same
            }
            None => f.value.same_as(&stored),
        };
        !same || f.spill != new_spill
    };
    {
        debug_assert!(
            !stored.contains_circ(),
            "an internal circular placeholder reached a cell"
        );

        let src = blocked.is_some() || read_spill;
        let (moved, replaced) = {
            let mut f = wb.model.formula_mut_quiet(fid);
            let (f, fh) = f.parts();

            let moved = changed || fh.spill_src != src;
            let replaced = std::mem::replace(&mut f.value, stored);
            f.spill = new_spill;
            fh.spill_kept = false;
            fh.member_retry = false;
            f.partial = None;
            fh.spill_src = src;
            (moved, replaced)
        };
        if moved {
            wb.model.note_formula_value(fid);
        }
        if src && wb.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
            wb.calc.state.spill_dirty.push(fid);
        }
        wb.calc.state.stores += 1;
        let stores = wb.calc.state.stores;
        wb.model.formula_value_mut(fid).set_stored(stores);
        wb.set_dirty(fid, false);
        if fast {
            drop_replaced(wb, replaced);
        }
    }
    {
        let sh = wb.model.sheet_mut(addr.sheet).unwrap();
        sh.spills.note_rows(sh.cells.sticky_bounds().map(|b| b.r1));
        match (new_spill, blocked) {
            (Some(r), _) if block.is_none() => sh.spills.set_active_alone(fid, r),
            (Some(r), _) => sh.spills.set_active(fid, r),
            (None, Some(r)) => sh.spills.set_blocked(fid, r),
            (None, None) => {
                sh.spills.remove(fid);
            }
        }
    }
    snapshot_holes(wb, addr.sheet, &[fid]);

    if !first_store
        && old_shape != new_shape
        && wb.model.formula(fid).array.is_none()
        && (old_spill.is_some() || new_spill.is_some() || old_shape != (1, 1))
    {
        wb.calc.state.spill_resized = true;
    }
    if changed {
        report.changed.push(addr);

        if wb.calc.state.walk.running {
            return;
        }

        let mut area: Option<Rect> = None;
        for r in [old_spill, new_spill].into_iter().flatten() {
            area = Some(area.map_or(r, |a| a.union_bounds(&r)));
        }
        if let Some(rect) = area {
            wb.calc.state.pre.clear();
            let mut deps = Vec::new();
            wb.calc
                .graph
                .dependents_of_rect(addr.sheet, &rect, &mut deps);
            if old_spill != new_spill {
                if let Some(sh) = wb.model.sheet(addr.sheet) {
                    for g in sh.spills.anchors_wanting_rect(&rect) {
                        if g != fid {
                            deps.push(g);
                        }
                    }
                }
            }

            let reread = old_spill != new_spill;
            for d in deps {
                if d != fid || reread {
                    mark_dirty(wb, d);
                }
            }
        }
    }
}

const REPLACED_BATCH: usize = 256;

const REPLACED_SMALL: usize = 64;

fn drop_replaced(wb: &mut BookMut<'_>, old: Value) {
    let Value::Array(a) = old else {
        return;
    };
    if a.data.len() > REPLACED_SMALL {
        rayon::spawn(move || drop(a));
        return;
    }
    let batch = &mut wb.calc.state.replaced;
    batch.push(Value::Array(a));
    if batch.len() >= REPLACED_BATCH {
        let gone = std::mem::take(batch);
        rayon::spawn(move || drop(gone));
    }
}

pub fn block_spill_at(wb: &mut BookMut<'_>, addr: CellAddr) {
    let Some(sh) = wb.model.sheet(addr.sheet) else {
        return;
    };
    let Some(fid) = sh.spills.owner_of(addr.row, addr.col) else {
        return;
    };
    let Some(rect) = sh.spills.active_rect(fid) else {
        return;
    };
    if wb.model.formula(fid).addr == addr {
        return;
    }
    {
        let mut f = wb.model.formula_mut(fid);
        f.value = Value::Error(XlError::SPILL);
        f.spill = None;
    }
    wb.model
        .sheet_mut(addr.sheet)
        .unwrap()
        .spills
        .set_blocked(fid, rect);
    wb.set_dirty(fid, true);
    wb.calc.state.dirty_list.push(fid);
    let mut deps = Vec::new();
    wb.calc
        .graph
        .dependents_of_rect(addr.sheet, &rect, &mut deps);
    for d in deps {
        if d != fid {
            mark_dirty(wb, d);
        }
    }
}

fn value_change(old: &Value, new: &Value) -> f64 {
    match (old, new) {
        (Value::Number(a), Value::Number(b)) => (a - b).abs(),
        (Value::Array(a), Value::Array(b)) if a.rows == b.rows && a.cols == b.cols => a
            .data
            .iter()
            .zip(b.data.iter())
            .map(|(x, y)| value_change(x, y))
            .fold(0.0, f64::max),
        (Value::Array(a), n @ Value::Number(_)) | (n @ Value::Number(_), Value::Array(a)) => a
            .data
            .iter()
            .map(|x| value_change(x, n))
            .fold(0.0, f64::max),
        _ => 0.0,
    }
}

pub fn note_circular(wb: &mut BookMut<'_>, fid: FormulaId) {
    let addr = wb.model.formula(fid).addr;
    if !wb
        .calc
        .state
        .circular_ref
        .iter()
        .any(|c| c.sheet == addr.sheet)
    {
        wb.calc.state.circular_ref.push(addr);
    }
}

fn volatile_by_position_only(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    let position = ["SHEET", "SHEETS"].map(xlcalc_formula::meta::lookup);
    let mut other = false;
    xlcalc_formula::formula::walk(&wb.model.formula(fid).formula.root, &mut |n| {
        if let xlcalc_formula::formula::Node::Func { id, .. } = n {
            other |= !position.contains(&Some(*id)) && crate::functions::def(*id).volatile();
        }
        if matches!(n, xlcalc_formula::formula::Node::Name { .. }) {
            other = true;
        }
    });
    !other
}

pub struct DirtyScope {
    pub sheet: SheetId,

    pub to_calc: Vec<SheetId>,

    pub listed: bool,
    pub rects: Vec<(SheetId, Rect)>,

    pub dest: Option<SheetId>,

    pub moved: rustc_hash::FxHashSet<FormulaId>,

    pub relocated: rustc_hash::FxHashSet<FormulaId>,

    pub forced: rustc_hash::FxHashSet<FormulaId>,

    pub before: Snapshot,

    pub spared: rustc_hash::FxHashSet<FormulaId>,

    pub keep_chain: bool,

    pub inert: bool,
}

#[derive(Clone, Default)]
pub struct Snapshot {
    entries: Vec<Option<SnapEntry>>,

    shadow: Vec<Option<u64>>,
}

#[derive(Clone)]
enum SnapEntry {
    Pure(std::sync::Arc<xlcalc_formula::formula::Formula>, CellAddr),
    Hashed(u64, CellAddr),
}

impl SnapEntry {
    fn addr(&self) -> CellAddr {
        match self {
            SnapEntry::Pure(_, a) | SnapEntry::Hashed(_, a) => *a,
        }
    }
}

impl Snapshot {
    fn text_key(text: &str) -> u64 {
        use std::hash::{Hash, Hasher};
        let mut h = std::collections::hash_map::DefaultHasher::new();
        text.hash(&mut h);
        h.finish()
    }

    fn get(&self, fid: &FormulaId) -> Option<&SnapEntry> {
        self.entries.get(*fid as usize).and_then(|e| e.as_ref())
    }

    fn same_text(
        &self,
        wb: crate::host::BookRef<'_>,
        fid: FormulaId,
        f: &xlcalc_model::workbook::FormulaCell,
    ) -> bool {
        let same = match self.get(&fid) {
            None => false,
            Some(SnapEntry::Hashed(t, _)) => *t == Snapshot::text_key(&wb.cell_text(fid)),
            Some(SnapEntry::Pure(tree, a)) => {
                if !matches!(
                    wb.model.cold(fid).text,
                    xlcalc_model::workbook::FormulaText::Printed(_)
                ) && std::sync::Arc::ptr_eq(tree, &f.formula)
                    && *a == f.addr
                {
                    true
                } else {
                    wb.print_node(&tree.root, *a) == *wb.cell_text(fid)
                }
            }
        };
        if let Some(Some(h)) = self.shadow.get(fid as usize) {
            debug_assert_eq!(
                same,
                *h == Snapshot::text_key(&wb.cell_text(fid)),
                "the snapshot's text predicate differs from the hash of the text"
            );
        }
        same
    }
}

fn host_position_flag(root: &Node) -> bool {
    fn post(n: &Node, area: &mut bool, hit: &mut bool) {
        match n {
            Node::Unary(_, x) | Node::Percent(x) | Node::Spill(x) | Node::Paren(x) => {
                post(x, area, hit)
            }
            Node::Ws { node, .. } => post(node, area, hit),
            Node::Binary(_, a, b) => {
                post(a, area, hit);
                post(b, area, hit);
            }
            Node::Func { id, args } => {
                args.iter().for_each(|a| post(a, area, hit));
                let name = crate::functions::def(*id).name;
                *hit |= matches!(name, "ROW" | "COLUMN")
                    || (*area && matches!(name, "INDEX" | "IFERROR" | "IFNA"));
            }
            Node::Ref(_, c) => *area |= !matches!(c, CRef::Cell { .. }),
            _ => {}
        }
    }
    let (mut area, mut hit) = (false, false);
    post(root, &mut area, &mut hit);

    let mut at = false;
    xlcalc_formula::formula::walk(root, &mut |n| {
        if let Node::Unary(xlcalc_parser::ast::UnaryOp::Implicit, x) = n {
            at |= matches!(&**x, Node::Ref(_, c) if !matches!(c, CRef::Cell { .. }));
        }
    });
    hit || at
}

impl DirtyScope {
    pub fn new(sheet: SheetId, before: Snapshot) -> Self {
        DirtyScope {
            sheet,
            to_calc: Vec::new(),
            listed: false,
            rects: Vec::new(),
            dest: None,
            moved: Default::default(),
            relocated: Default::default(),
            forced: Default::default(),
            before,
            spared: Default::default(),
            keep_chain: false,
            inert: false,
        }
    }

    pub fn dirties(&self, wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
        let f = wb.model.formula(fid);

        if !self.listed
            && self.to_calc.contains(&f.addr.sheet)
            && (self.spared.is_empty() || !self.spared.contains(&fid))
        {
            return true;
        }
        if self.forced.contains(&fid) {
            return true;
        }

        if self.listed
            && !wb.calc.state.volatile.contains(&fid)
            && !wb.calc.state.host_volatile.contains(&fid)
            && crate::host::calls_host(wb, &f.formula)
        {
            return false;
        }
        if self.moved.contains(&fid) {
            return true;
        }
        let unchanged = self.before.get(&fid).is_some_and(|e| {
            (e.addr() == f.addr || self.relocated.contains(&fid))
                && self.before.same_text(wb, fid, f)
        });
        let volatile = wb.calc.state.volatile.contains(&fid);
        if self.relocated.contains(&fid)
            && self.before.get(&fid).is_some_and(|e| e.addr() != f.addr)
            && host_position_flag(&f.formula.root)
        {
            return true;
        }
        if unchanged && !volatile && self.spared.contains(&fid) {
            return false;
        }

        let carried = f.array.is_some() && self.relocated.contains(&fid);
        if !unchanged
            || volatile
            || (!carried
                && (f.spill.is_some() || f.array.is_some() || matches!(f.value, Value::Array(_))))
        {
            return true;
        }
        if self.listed {
            return false;
        }
        if self.to_calc.contains(&f.addr.sheet) {
            return true;
        }

        if !self.keep_chain && (self.xal_forced(wb, f) || self.name_forced(wb, f)) {
            return true;
        }
        f.precedents.iter().any(|p| match p {
            xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => self
                .rects
                .iter()
                .any(|(rs, x)| rs == s && x.contains(*r, *c)),
            xlcalc_model::workbook::precs::Prec::Range(s, x) => {
                self.rects.iter().any(|(rs, y)| rs == s && y.intersects(x))
            }

            xlcalc_model::workbook::precs::Prec::Name(_) => false,
        })
    }

    fn name_forced(
        &self,
        wb: crate::host::BookRef<'_>,
        f: &xlcalc_model::workbook::FormulaCell,
    ) -> bool {
        let mut seen = Vec::new();
        self.uses_listed_name(wb, &f.formula.root, NameUse::Cell(f.addr.sheet), &mut seen)
    }

    fn uses_listed_name<'a>(
        &self,
        wb: crate::host::BookRef<'a>,
        root: &Node,
        from: NameUse<'_>,
        seen: &mut Vec<*const xlcalc_model::workbook::NameDef>,
    ) -> bool {
        let mut used: Vec<&'a xlcalc_model::workbook::NameDef> = Vec::new();
        xlcalc_formula::formula::walk(root, &mut |n| {
            let (key, sheet) = match n {
                Node::Name { key, sheet, .. } => (key, sheet.as_ref()),
                Node::NamedCall { key, .. } => (key, None),
                _ => return,
            };
            used.extend(from.bind(wb, key, sheet));
        });
        used.into_iter().any(|def| {
            let id = std::ptr::from_ref(def);
            if seen.contains(&id) {
                return false;
            }
            seen.push(id);
            self.name_listed(wb, def)
                || self.uses_listed_name(wb, &def.formula.root, NameUse::Name(def), seen)
        })
    }

    fn name_listed(
        &self,
        wb: crate::host::BookRef<'_>,
        def: &xlcalc_model::workbook::NameDef,
    ) -> bool {
        let mut hit = false;
        xlcalc_formula::formula::walk(&def.formula.root, &mut |n| {
            hit |= match n {
                Node::Ref(SheetRef::Current, _) | Node::DeadRef(SheetRef::Current) => {
                    def.scope.is_some_and(|s| self.adjusted(s))
                }
                _ => self.links_adjusted(wb, n),
            };
        });
        hit
    }

    fn adjusted(&self, s: SheetId) -> bool {
        s == self.sheet || self.dest == Some(s)
    }

    fn links_adjusted(&self, wb: crate::host::BookRef<'_>, n: &Node) -> bool {
        match n {
            Node::Ref(sr, _) | Node::DeadRef(sr) => match sr {
                SheetRef::Sheet(s) => self.adjusted(*s),
                SheetRef::Span(a, b) => {
                    let pos = |s: SheetId| wb.model.sheet_position(s);
                    match (pos(*a), pos(*b)) {
                        (Some(a), Some(b)) => [Some(self.sheet), self.dest]
                            .into_iter()
                            .flatten()
                            .any(|s| pos(s).is_some_and(|p| a.min(b) <= p && p <= a.max(b))),
                        _ => false,
                    }
                }
                _ => false,
            },
            Node::StructRef { table, .. } => wb
                .model
                .tables
                .iter()
                .find(|t| t.name.eq_ignore_ascii_case(table))
                .is_some_and(|t| self.adjusted(t.sheet)),
            _ => false,
        }
    }

    fn xal_forced(
        &self,
        wb: crate::host::BookRef<'_>,
        f: &xlcalc_model::workbook::FormulaCell,
    ) -> bool {
        if self.dest.is_none() && f.addr.sheet == self.sheet {
            return false;
        }
        let mut hit = false;
        xlcalc_formula::formula::walk(&f.formula.root, &mut |n| hit |= self.links_adjusted(wb, n));
        hit
    }
}

#[derive(Clone, Copy)]
enum NameUse<'a> {
    Cell(SheetId),
    Name(&'a xlcalc_model::workbook::NameDef),
}

impl NameUse<'_> {
    fn bind<'w>(
        self,
        wb: crate::host::BookRef<'w>,
        key: &str,
        sheet: Option<&SheetRef>,
    ) -> Option<&'w xlcalc_model::workbook::NameDef> {
        match sheet {
            Some(SheetRef::Sheet(s)) if wb.model.names.was_deleted(key, *s) => {
                return wb.model.names.get(key, Some(*s));
            }
            Some(SheetRef::Sheet(s)) => return wb.model.names.lookup(key, *s),
            Some(SheetRef::Missing(_)) => return None,
            _ => {}
        }
        match self {
            NameUse::Cell(s) => wb.model.names.lookup(key, s),
            NameUse::Name(def) => match def.scope {
                Some(s)
                    if !wb.model.names.bound_global(
                        s,
                        &xlcalc_core::text::name_key(&def.name),
                        key,
                    ) =>
                {
                    wb.model.names.lookup(key, s)
                }
                _ => wb.model.names.get(key, None),
            },
        }
    }
}

impl crate::host::BookRef<'_> {
    pub fn formula_snapshot(&self) -> Snapshot {
        self.formula_snapshot_without(None)
    }

    pub fn formula_snapshot_without(&self, skip: Option<SheetId>) -> Snapshot {
        let mut v: Vec<Option<SnapEntry>> = vec![None; self.model.formulas.len()];
        let mut shadow = Vec::new();
        if cfg!(debug_assertions) {
            shadow = vec![None; self.model.formulas.len()];
        }
        for f in self.model.formula_ids() {
            let c = self.model.formula(f);
            if skip == Some(c.addr.sheet) {
                continue;
            }
            v[f as usize] = Some(
                if matches!(
                    self.model.cold(f).text,
                    xlcalc_model::workbook::FormulaText::Printed(_)
                ) {
                    SnapEntry::Hashed(Snapshot::text_key(&self.cell_text(f)), c.addr)
                } else {
                    SnapEntry::Pure(c.formula.clone(), c.addr)
                },
            );
            if cfg!(debug_assertions) {
                shadow[f as usize] = Some(Snapshot::text_key(&self.cell_text(f)));
            }
        }
        Snapshot { entries: v, shadow }
    }
}

impl crate::host::BookRef<'_> {
    pub fn plain_refs_touch(&self, sheet: SheetId, rect: Rect) -> bool {
        let mut deps = Vec::new();
        self.calc.graph.dependents_of_rect(sheet, &rect, &mut deps);
        let hit =
            |v: Vec<(SheetId, Rect)>| v.iter().any(|(s, r)| *s == sheet && r.intersects(&rect));
        deps.iter().any(|&fid| {
            let f = self.model.formula(fid);
            hit(crate::graph::plain_ref_rects(*self, &f.formula, f.addr))
        }) || self.model.names.iter().any(|n| {
            if !self.model.names.is_visible(&n.name.to_uppercase(), n.scope) {
                return false;
            }

            let mut relative = false;
            xlcalc_formula::formula::walk(&n.formula.root, &mut |x| {
                if let Node::Ref(_, c) = x {
                    relative |= match *c {
                        CRef::Cell { row, col } => !row.abs || !col.abs,
                        CRef::Area { r0, c0, r1, c1 } => !(r0.abs && c0.abs && r1.abs && c1.abs),
                        CRef::Cols { c0, c1 } => !(c0.abs && c1.abs),
                        CRef::Rows { r0, r1 } => !(r0.abs && r1.abs),
                    };
                }
            });
            !relative && hit(crate::graph::plain_ref_rects(*self, &n.formula, n.host()))
        })
    }
}

#[cfg(test)]
mod dedup_tests {
    use super::*;
    use xlcalc_core::address::SheetId;

    fn reference(list: &[CellAddr]) -> Vec<CellAddr> {
        let mut seen = FxHashSet::default();
        list.iter().copied().filter(|a| seen.insert(*a)).collect()
    }

    #[test]
    fn dedup_keep_first_matches_the_hash_set() {
        let mut s = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = move |m: u64| {
            s ^= s << 13;
            s ^= s >> 7;
            s ^= s << 17;
            s % m
        };
        let at = |sh: u64, r: u64, c: u64| CellAddr {
            sheet: SheetId(sh as u32),
            row: r as u32,
            col: c as u32,
        };
        for round in 0..2000u64 {
            let n = next(60) as usize;
            let (sheets, rows, cols) = (1 + next(3), 1 + next(40), 1 + next(4));
            let mut list: Vec<CellAddr> = (0..n)
                .map(|_| at(next(sheets), next(rows), next(cols)))
                .collect();
            match round % 5 {
                0 => {
                    list.sort();
                    list.dedup();
                }
                1 => {
                    list.sort();
                    list.dedup();
                    list.reverse();
                }
                2 => list.sort(),
                3 if list.len() > 2 => {
                    list.sort();
                    list.dedup();
                    let first = list[0];
                    list.push(first);
                }
                _ => {}
            }
            let want = reference(&list);
            dedup_keep_first(&mut list);
            assert_eq!(list, want, "round {round}");
        }
    }
}
