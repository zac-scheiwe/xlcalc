use crate::host::BookMut;
use crate::volkern::Kernel;
use rayon::prelude::*;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering::Relaxed};
use xlcalc_model::workbook::FormulaId;

pub const GAMMA: u64 = 0x9E37_79B9_7F4A_7C15;

const MIN_VOLATILE: usize = 2048;

struct Entry {
    id: FormulaId,

    value: xlcalc_core::Value,

    base: u64,
    draws: u32,
    live: bool,

    plain: bool,
}

#[derive(Default)]
pub struct Precomputed {
    slot: Vec<u32>,

    entries: Vec<Entry>,
    live: usize,

    kernels: Vec<Kernel>,
}

const PAR_DROP: usize = 4096;

impl Precomputed {
    #[inline]
    pub fn clear(&mut self) {
        if self.entries.is_empty() {
        } else if self.live == 0 {
            unsafe { self.entries.set_len(0) };
        } else {
            self.drop_entries();
            self.live = 0;
        }
    }

    fn drop_entries(&mut self) {
        if self.entries.len() >= PAR_DROP {
            self.entries.par_drain(..).for_each(drop);
        } else {
            self.entries.clear();
        }
    }

    #[inline]
    pub fn any_live(&self) -> bool {
        self.live > 0
    }

    #[inline]
    pub fn plain_entry(&self, fid: FormulaId) -> Option<(u32, u64, u32)> {
        let i = *self.slot.get(fid as usize)?;
        let e = self.entries.get(i as usize)?;
        (e.id == fid && e.live && e.plain).then_some((i, e.base, e.draws))
    }

    pub fn take_entries<T: Send>(
        &mut self,
        run: &[(u32, u32)],
        f: impl Fn(u32, xlcalc_core::Value) -> T + Sync + Send,
    ) -> Vec<T> {
        let len = self.entries.len();
        #[cfg(debug_assertions)]
        {
            let mut seen = vec![false; len];
            for &(_, i) in run {
                assert!(
                    !std::mem::replace(&mut seen[i as usize], true),
                    "an entry taken twice"
                );
            }
        }
        let entries = EntriesPtr(self.entries.as_mut_ptr());
        let mut out = Vec::with_capacity(run.len());
        run.par_iter()
            .with_min_len(1024)
            .map(|&(k, i)| {
                let entries = &entries;
                assert!((i as usize) < len);

                let e = unsafe { &mut *entries.0.add(i as usize) };
                debug_assert!(e.live && e.plain);
                e.live = false;
                f(
                    k,
                    std::mem::replace(&mut e.value, xlcalc_core::Value::Number(0.0)),
                )
            })
            .collect_into_vec(&mut out);
        self.live -= run.len();
        out
    }

    pub fn take_run<P: Send>(
        &mut self,
        run: &[(u32, u32)],
        chunk: usize,
        f: impl Fn(usize, &mut Taken<'_>) -> P + Sync + Send,
    ) -> Vec<P> {
        let len = self.entries.len();
        #[cfg(debug_assertions)]
        {
            let mut seen = vec![false; len];
            for &(_, i) in run {
                assert!(
                    !std::mem::replace(&mut seen[i as usize], true),
                    "an entry taken twice"
                );
            }
        }
        assert!(run.iter().all(|&(_, i)| (i as usize) < len));
        let entries = EntriesPtr(self.entries.as_mut_ptr());
        let out = run
            .par_chunks(chunk.max(1))
            .enumerate()
            .map(|(c, part)| {
                let mut taken = Taken {
                    entries: &entries,
                    part: part.iter(),
                };
                f(c * chunk.max(1), &mut taken)
            })
            .collect();
        self.live -= run.len();
        out
    }

    pub(crate) fn fill(&mut self, values: Vec<(FormulaId, xlcalc_core::Value)>, formulas: usize) {
        self.clear();
        if self.slot.len() < formulas {
            self.slot.resize(formulas, u32::MAX);
        }
        self.live = values.len();
        for (i, (id, value)) in values.into_iter().enumerate() {
            self.slot[id as usize] = i as u32;
            self.entries.push(Entry {
                id,
                value,
                base: 0,
                draws: 0,
                live: true,
                plain: false,
            });
        }
    }

    #[inline]
    pub fn take(&mut self, fid: FormulaId, rng: &AtomicU64) -> Option<xlcalc_core::Value> {
        if self.live == 0 {
            return None;
        }
        let i = *self.slot.get(fid as usize)? as usize;
        let e = self.entries.get_mut(i)?;
        if e.id != fid || !e.live {
            return None;
        }
        e.live = false;
        self.live -= 1;
        if e.draws > 0 {
            if rng.load(Relaxed) != e.base {
                e.value = xlcalc_core::Value::Blank;
                return None;
            }
            rng.store(
                e.base.wrapping_add(GAMMA.wrapping_mul(e.draws as u64)),
                Relaxed,
            );
        }
        Some(std::mem::replace(
            &mut e.value,
            xlcalc_core::Value::Number(0.0),
        ))
    }
}

struct EntriesPtr(*mut Entry);

unsafe impl Send for EntriesPtr {}

unsafe impl Sync for EntriesPtr {}

pub struct Taken<'a> {
    entries: &'a EntriesPtr,
    part: std::slice::Iter<'a, (u32, u32)>,
}

impl Iterator for Taken<'_> {
    type Item = (u32, xlcalc_core::Value);

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        let &(k, i) = self.part.next()?;

        let e = unsafe { &mut *self.entries.0.add(i as usize) };
        debug_assert!(e.live && e.plain);
        e.live = false;
        Some((
            k,
            std::mem::replace(&mut e.value, xlcalc_core::Value::Number(0.0)),
        ))
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Class {
    Plain,

    Clock,

    Draw(u32),

    Barrier,
}

struct Ids {
    rand: u16,
    between: u16,
    array: u16,
    today: u16,
    now: u16,
    offset: u16,
    indirect: u16,
}

fn ids() -> &'static Ids {
    static IDS: std::sync::OnceLock<Ids> = std::sync::OnceLock::new();
    IDS.get_or_init(|| {
        let id = |n: &str| xlcalc_formula::meta::lookup(n).unwrap_or(u16::MAX);
        Ids {
            rand: id("RAND"),
            between: id("RANDBETWEEN"),
            array: id("RANDARRAY"),
            today: id("TODAY"),
            now: id("NOW"),
            offset: id("OFFSET"),
            indirect: id("INDIRECT"),
        }
    })
}

pub fn class_byte(formula: &xlcalc_formula::formula::Formula) -> u8 {
    let cell = &formula.dynamic.2;
    match cell.load(Relaxed) {
        0 => {}
        k => return k,
    }
    let k = match classify_tree(formula) {
        Class::Plain => 1,
        Class::Clock => 2,
        Class::Barrier => 3,
        Class::Draw(k) => k as u8 + 4,
    };
    cell.store(k, Relaxed);
    k
}

fn class_of(k: u8) -> Class {
    match k {
        1 => Class::Plain,
        2 => Class::Clock,
        3 => Class::Barrier,
        k => Class::Draw(k as u32 - 4),
    }
}

fn classify_tree(formula: &xlcalc_formula::formula::Formula) -> Class {
    use xlcalc_formula::formula::Node;
    let ids = ids();
    let (mut draws, mut other, mut barrier) = (0u32, false, false);
    xlcalc_formula::formula::walk(&formula.root, &mut |n| match n {
        Node::Func { id, .. } => {
            let id = *id;
            if id == ids.rand || id == ids.between {
                draws += 1;
            } else if id == ids.array {
                barrier = true;
            } else if id == ids.today || id == ids.now || id == ids.offset || id == ids.indirect {
            } else if crate::functions::def(id).volatile() {
                other = true;
            }
        }
        Node::NamedCall { .. }
        | Node::Call { .. }
        | Node::Lambda(_)
        | Node::Let { .. }
        | Node::Local { .. } => barrier = true,
        _ => {}
    });
    if barrier || draws > 200 {
        Class::Barrier
    } else if other {
        Class::Plain
    } else if draws > 0 {
        Class::Draw(draws)
    } else {
        Class::Clock
    }
}

pub fn precompute(wb: &mut BookMut<'_>) -> bool {
    if wb.calc.options.legacy_sched
        || wb.model.settings.threads == 1
        || wb.model.settings.iteration
        || wb.calc.state.volatile.len() < MIN_VOLATILE
        || wb.model.names.volatile_defs() > 0
    {
        return false;
    }
    wb.calc.state.pre.clear();
    let pass = wb.calc.state.pass;
    let rng0 = wb.calc.state.rng.load(Relaxed);
    let fast = AtomicU64::new(0);

    let mut entries = std::mem::take(&mut wb.calc.state.pre.entries);

    let mut fresh: Vec<(FormulaId, u8)> = Vec::new();

    let kernels_on = !wb.calc.options.no_vol_kernel && !wb.calc.options.no_fast_scalar;

    let mut kernels = std::mem::take(&mut wb.calc.state.pre.kernels);
    if kernels_on {
        grow_kernels(&mut kernels, wb.model.formulas.len());
    }
    let table = Table(kernels.as_mut_ptr());
    let table_len = kernels.len();

    let cands: Vec<(FormulaId, Class, u8)> = {
        let wb_ref = wb.book();
        let table = &table;
        let cands = wb_ref
            .model
            .hot
            .par_iter()
            .enumerate()
            .with_min_len(4096)
            .filter_map(|(i, h)| {
                if !h.volatile() || !h.dirty || h.circular_pass == pass || h.legacy_array() {
                    return None;
                }
                if wb_ref
                    .model
                    .sheet(h.addr().sheet)
                    .is_none_or(|s| s.kind.is_macro())
                {
                    return None;
                }
                let f = i as FormulaId;
                Some(match h.class() {
                    0 => {
                        let formula = &wb_ref.model.formula(f).formula;
                        let k = class_byte(formula);
                        let class = class_of(k);
                        if kernels_on && matches!(class, Class::Clock | Class::Draw(_)) {
                            assert!(i < table_len);

                            unsafe { *table.0.add(i) = crate::volkern::compile(formula) };
                        }
                        (f, class, k)
                    }
                    k => (f, class_of(k), 0),
                })
            })
            .collect();
        #[cfg(debug_assertions)]
        {
            let mut live: Vec<FormulaId> = wb_ref.calc.state.volatile.iter().copied().collect();
            live.sort_unstable();
            let bits: Vec<FormulaId> = wb_ref
                .model
                .formula_ids()
                .filter(|&f| wb_ref.model.hot(f).volatile())
                .collect();
            debug_assert_eq!(live, bits, "the volatile bits are the volatile set");
        }
        cands
    };
    wb.calc.state.pre.kernels = kernels;
    fresh.extend(cands.iter().filter(|c| c.2 != 0).map(|c| (c.0, c.2)));
    for (f, k) in fresh {
        wb.model.set_class(f, k);
    }

    let stale = AtomicBool::new(false);
    let kernel_hits = AtomicU64::new(0);
    let computed = {
        let wb_ref = wb.book();
        cands.len() >= MIN_VOLATILE && {
            let mut order: Vec<(i64, u32)> = (0..cands.len() as u32)
                .into_par_iter()
                .filter(|&i| matches!(cands[i as usize].1, Class::Draw(_) | Class::Barrier))
                .map(|i| (wb_ref.model.hot(cands[i as usize].0).seq, i))
                .collect();
            if !order.windows(2).all(|w| w[0].0 < w[1].0) {
                order.par_sort_unstable_by_key(|&(seq, _)| seq);
            }
            let mut bases: Vec<Option<u64>> = vec![None; cands.len()];
            let mut used = 0u64;
            for &(_, i) in &order {
                match cands[i as usize].1 {
                    Class::Draw(n) => {
                        bases[i as usize] = Some(rng0.wrapping_add(GAMMA.wrapping_mul(used)));
                        used += n as u64;
                    }
                    _ => break,
                }
            }
            let lanes = Lanes {
                fast: &fast,
                kernels: kernels_on.then_some(&wb_ref.calc.state.pre.kernels[..]),
                kernel_hits: &kernel_hits,
                stale: &stale,
            };
            let cands = &cands;

            (0..cands.len())
                .into_par_iter()
                .with_min_len(256)
                .map_init(
                    || {
                        (
                            Vec::new(),
                            crate::functions::textfmt::FormatCache::default(),
                        )
                    },
                    |(probe, formats), i| {
                        let (fid, class, ..) = cands[i];
                        ahead(wb_ref, fid, class, bases[i], probe, formats, &lanes).unwrap_or(
                            Entry {
                                id: fid,
                                value: xlcalc_core::Value::Blank,
                                base: 0,
                                draws: 0,
                                live: false,
                                plain: false,
                            },
                        )
                    },
                )
                .collect_into_vec(&mut entries);
            true
        }
    };
    if stale.into_inner() {
        let fix: Vec<(FormulaId, Kernel)> = {
            let wb_ref = wb.book();
            let kernels = &wb_ref.calc.state.pre.kernels;
            cands
                .par_iter()
                .filter(|c| matches!(c.1, Class::Clock | Class::Draw(_)))
                .filter_map(|c| {
                    let formula = &wb_ref.model.formula(c.0).formula;
                    (!kernels.get(c.0 as usize).is_some_and(|k| k.is_of(formula)))
                        .then(|| (c.0, crate::volkern::compile(formula)))
                })
                .collect()
        };
        let kernels = &mut wb.calc.state.pre.kernels;
        grow_kernels(kernels, wb.model.formulas.len());
        for (f, k) in fix {
            kernels[f as usize] = k;
        }
    }
    wb.calc.stats.ahead_kernel += kernel_hits.into_inner();
    let pre = &mut wb.calc.state.pre;
    pre.entries = entries;
    if !computed {
        pre.drop_entries();
        return true;
    }

    if wb.calc.state.rng.load(Relaxed) != rng0 {
        wb.calc.state.rng.store(rng0, Relaxed);
        pre.drop_entries();
        return true;
    }
    wb.calc.stats.ahead_fast += fast.into_inner();
    if pre.slot.len() < wb.model.formulas.len() {
        pre.slot.resize(wb.model.formulas.len(), u32::MAX);
    }

    let slots = SlotsPtr(pre.slot.as_mut_ptr());
    let n = pre.slot.len();
    let slots = &slots;
    pre.live = pre
        .entries
        .par_iter()
        .enumerate()
        .with_min_len(4096)
        .map(|(i, e)| {
            assert!((e.id as usize) < n);

            unsafe { *slots.0.add(e.id as usize) = i as u32 };
            e.live as usize
        })
        .sum();
    true
}

struct SlotsPtr(*mut u32);

unsafe impl Send for SlotsPtr {}

unsafe impl Sync for SlotsPtr {}

struct Table(*mut Kernel);

unsafe impl Send for Table {}

unsafe impl Sync for Table {}

fn grow_kernels(kernels: &mut Vec<Kernel>, n: usize) {
    if kernels.len() < n {
        kernels.par_extend(
            (kernels.len()..n)
                .into_par_iter()
                .map(|_| Kernel::default()),
        );
    }
}

struct Lanes<'a> {
    fast: &'a AtomicU64,
    kernels: Option<&'a [Kernel]>,
    kernel_hits: &'a AtomicU64,
    stale: &'a AtomicBool,
}

fn ahead(
    wb_ref: crate::host::BookRef<'_>,
    fid: FormulaId,
    class: Class,
    base: Option<u64>,
    probe: &mut Vec<FormulaId>,
    formats: &mut crate::functions::textfmt::FormatCache,
    lanes: &Lanes<'_>,
) -> Option<Entry> {
    let (base, want) = match class {
        Class::Clock => (0, 0),
        Class::Draw(n) => (base?, n),
        _ => return None,
    };
    let draw = (want > 0).then_some(base);
    if let Some(kernels) = lanes.kernels {
        let f = wb_ref.model.formula(fid);
        match kernels.get(fid as usize) {
            Some(k) if k.is_of(&f.formula) => {
                if k.answers() {
                    if let Some((v, took)) = k.run(wb_ref, fid, f.addr, draw) {
                        if took == want {
                            #[cfg(debug_assertions)]
                            kernel_check(wb_ref, fid, formats, draw, &v, took);
                            lanes.fast.fetch_add(1, Relaxed);
                            lanes.kernel_hits.fetch_add(1, Relaxed);

                            let h = wb_ref.model.hot(fid);
                            let plain = !h.shaped() && !h.spill_src;
                            debug_assert_eq!(
                                plain,
                                crate::calc::plain_result(wb_ref, fid, &v, false)
                            );
                            return Some(Entry {
                                id: fid,
                                value: v,
                                base,
                                draws: want,
                                live: true,
                                plain,
                            });
                        }
                    }
                }
            }
            _ => lanes.stale.store(true, Relaxed),
        }
    }
    probe.clear();
    crate::calc::dirty_precedents_limited(wb_ref, fid, probe, 0);
    if !probe.is_empty() {
        return None;
    }

    if let Some((v, took)) = crate::calc_fast::try_eval_ahead(wb_ref, fid, formats, draw) {
        if took == want {
            lanes.fast.fetch_add(1, Relaxed);
            let plain = crate::calc::plain_result(wb_ref, fid, &v, false);
            return Some(Entry {
                id: fid,
                value: v,
                base,
                draws: want,
                live: true,
                plain,
            });
        }
    }
    let f = wb_ref.model.formula(fid);
    let mut ctx = crate::eval::EvalCtx::for_formula(wb_ref, f.addr, fid);
    ctx.parallel = true;
    if want > 0 {
        ctx.draw.set(Some((base, 0)));
    }
    let v = crate::eval::eval_formula(&mut ctx, &f.formula.root);
    let took = ctx.draw.take().map_or(0, |d| d.1);
    let o = &ctx.observed;
    if took != want
        || ctx.interrupt.is_some()
        || o.read_own
        || o.needs_serial
        || o.partial
        || o.read_dirty
        || o.abandoned
        || o.active_cse.is_some()
        || o.host_volatile.is_some()
        || o.read_spill
        || o.spill_masked
        || matches!(v, xlcalc_core::Value::Array(_))
    {
        return None;
    }
    let plain = crate::calc::plain_result(wb_ref, fid, &v, false);
    Some(Entry {
        id: fid,
        value: v,
        base,
        draws: want,
        live: true,
        plain,
    })
}

#[cfg(debug_assertions)]
fn kernel_check(
    wb_ref: crate::host::BookRef<'_>,
    fid: FormulaId,
    formats: &mut crate::functions::textfmt::FormatCache,
    draw: Option<u64>,
    v: &xlcalc_core::Value,
    took: u32,
) {
    let mut probe = Vec::new();
    crate::calc::dirty_precedents_limited(wb_ref, fid, &mut probe, 0);
    assert!(
        probe.is_empty(),
        "a kernel answered with an uncalculated precedent"
    );
    let lane = crate::calc_fast::try_eval_ahead(wb_ref, fid, formats, draw);
    assert_eq!(
        lane.map(|(v, t)| (format!("{v:?}"), t)),
        Some((format!("{v:?}"), took)),
        "a kernel answered other than the fast lane"
    );
}
