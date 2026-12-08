use xlcalc_calc::workbook::ScratchBook;
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::{Value, XlError};
use xlcalc_model::colwidth::PivotFit;
use xlcalc_model::workbook::pivot_data::option_string_value;
use xlcalc_model::workbook::pivot_data::sub_func;
use xlcalc_model::workbook::pivot_data::Ax;
use xlcalc_model::workbook::pivot_data::AxItem;
use xlcalc_model::workbook::pivot_data::Func;
use xlcalc_model::workbook::pivot_data::Item;
use xlcalc_model::workbook::pivot_data::PivotCache;
use xlcalc_model::workbook::pivot_data::PivotTable;
use xlcalc_model::workbook::pivot_data::RCell;
use xlcalc_model::workbook::pivot_data::Ranges;
use xlcalc_model::workbook::pivot_data::Rendered;
use xlcalc_model::workbook::pivot_data::SelLine;
use xlcalc_model::workbook::pivot_data::ValueKey;
use xlcalc_model::workbook::pivot_data::{BASE_NEXT, BASE_PREVIOUS};
use xlcalc_model::workbook::pivot_query::display_order;
use xlcalc_model::workbook::pivot_query::item_order;
use xlcalc_model::workbook::pivot_query::map_idents;
use xlcalc_model::workbook::Model;
mod show;

const BUTTON_PX: u32 = 25;

const PARENT_PX: u32 = 19;

fn compact_indent_px(level: u32, step: i32) -> u32 {
    const MEASURED: [[u32; 2]; 3] = [[18, 36], [24, 49], [37, 74]];
    match (step, level) {
        (i32::MIN..=0, _) => 0,
        (1..=3, 1..=2) => MEASURED[step as usize - 1][level as usize - 1],
        (1..=3, _) => MEASURED[step as usize - 1][0] * level,
        (n, _) => 12 * n as u32 * level,
    }
}

fn nums(vals: &[&Value]) -> Vec<f64> {
    vals.iter()
        .filter_map(|v| match v {
            Value::Number(n) => Some(*n),
            _ => None,
        })
        .collect()
}

fn subst_fields(
    c: &PivotCache,
    formula: &str,
    mut value: impl FnMut(usize) -> Option<f64>,
) -> Option<String> {
    subst_idents(formula, |name| {
        let f = c
            .fields
            .iter()
            .position(|f| f.name.eq_ignore_ascii_case(name))?;
        value(f)
    })
}

fn exact_literal(v: f64) -> String {
    if !v.is_finite() {
        return format!("{v:?}");
    }
    if v.abs() >= 1e307 {
        return format!("({}*16)", exact_literal(v / 16.0));
    }
    let head: f64 = format!("{v:.14e}").parse().unwrap_or(v);
    let rest = v - head;
    if rest == 0.0 {
        format!("({head:?})")
    } else {
        format!("({head:?}+({rest:?}))")
    }
}

fn subst_idents(formula: &str, mut value: impl FnMut(&str) -> Option<f64>) -> Option<String> {
    map_idents(formula, |n| value(n).map(exact_literal))
}

pub fn calc_formula_valid(c: &PivotCache, formula: &str) -> bool {
    let Some(text) = subst_fields(c, formula, |_| Some(1.0)) else {
        return false;
    };
    let wb = ScratchBook::new();
    let at = CellAddr::new(wb.model.active_sheet(), 0, 0);
    wb.model
        .compile_normalized(&text, at, xlcalc_model::workbook::CompileEnv::default())
        .is_ok()
}

fn sx_snap(x: f64, acc: f64) -> f64 {
    let exp = |v: f64| ((v.to_bits() >> 52) & 0x7ff) as i32;
    if exp(x) - exp(acc) >= 50 {
        0.0
    } else {
        acc
    }
}

fn partition(mut arr: Vec<usize>, pass: impl Fn(usize) -> bool) -> Vec<usize> {
    let (mut i, mut j) = (0, arr.len());
    while i < j {
        if pass(arr[i]) {
            i += 1;
        } else {
            j -= 1;
            arr.swap(i, j);
        }
    }
    arr.truncate(i);
    arr
}

pub fn aggregate(func: Func, vals: &[&Value]) -> Value {
    if vals.iter().all(|v| matches!(v, Value::Blank)) {
        return Value::Blank;
    }
    let n = nums(vals);
    let count = n.len() as f64;

    if !matches!(
        func,
        xlcalc_model::workbook::pivot_data::Func::Count
            | xlcalc_model::workbook::pivot_data::Func::CountNums
    ) {
        if let Some(Value::Error(e)) = vals.iter().find(|v| matches!(v, Value::Error(_))) {
            return Value::Error(*e);
        }
    }

    let fold =
        |step: fn(f64, f64) -> f64| n.iter().skip(1).fold(n[0], |a, &x| sx_snap(x, step(a, x)));
    let sum = || n.iter().fold(0.0, |a, &x| sx_snap(x, a + x));
    match func {
        xlcalc_model::workbook::pivot_data::Func::Sum => Value::Number(sum()),
        xlcalc_model::workbook::pivot_data::Func::Count => {
            Value::Number(vals.iter().filter(|v| !matches!(v, Value::Blank)).count() as f64)
        }
        xlcalc_model::workbook::pivot_data::Func::CountNums => Value::Number(count),
        xlcalc_model::workbook::pivot_data::Func::Average => {
            if let Some(Value::Error(e)) = vals.iter().find(|v| matches!(v, Value::Error(_))) {
                return Value::Error(*e);
            }
            if n.is_empty() {
                Value::Error(XlError::DIV0)
            } else {
                Value::Number(sum() / count)
            }
        }
        xlcalc_model::workbook::pivot_data::Func::Max
        | xlcalc_model::workbook::pivot_data::Func::Min
        | xlcalc_model::workbook::pivot_data::Func::Product
            if n.is_empty() =>
        {
            Value::Number(0.0)
        }
        xlcalc_model::workbook::pivot_data::Func::Max => Value::Number(fold(f64::max)),
        xlcalc_model::workbook::pivot_data::Func::Min => Value::Number(fold(f64::min)),
        xlcalc_model::workbook::pivot_data::Func::Product => Value::Number(fold(|a, x| a * x)),
        xlcalc_model::workbook::pivot_data::Func::StdDev
        | xlcalc_model::workbook::pivot_data::Func::Var
        | xlcalc_model::workbook::pivot_data::Func::StdDevP
        | xlcalc_model::workbook::pivot_data::Func::VarP => {
            let pop = matches!(
                func,
                xlcalc_model::workbook::pivot_data::Func::StdDevP
                    | xlcalc_model::workbook::pivot_data::Func::VarP
            );
            let min = if pop { 1 } else { 2 };
            if n.len() < min {
                return Value::Error(XlError::DIV0);
            }
            let var = pivot_var(&n, !pop);
            if matches!(
                func,
                xlcalc_model::workbook::pivot_data::Func::StdDev
                    | xlcalc_model::workbook::pivot_data::Func::StdDevP
            ) {
                Value::Number(xlcalc_core::x87::sqrt(var))
            } else {
                Value::Number(var)
            }
        }
    }
}

fn pivot_sq(v: &[f64]) -> (f64, f64) {
    use xlcalc_core::x87;
    let (mut s, mut q) = (0.0f64, 0.0f64);
    for &x in v {
        s = x87::add(s, x);
        q = x87::add(x87::mul(x, x), q);
    }
    (s, q)
}

fn pivot_var_sq(nf: f64, s: f64, q: f64, sample: bool) -> f64 {
    use xlcalc_core::x87;
    let t = x87::mul(s, s);
    if sample {
        x87::div(x87::sub(q, x87::div(t, nf)), nf - 1.0)
    } else {
        x87::div(x87::sub(x87::mul(q, nf), t), x87::mul(nf, nf))
    }
}
fn pivot_var(v: &[f64], sample: bool) -> f64 {
    let (s, q) = pivot_sq(v);
    pivot_var_sq(v.len() as f64, s, q, sample)
}

struct FormBuf {
    slots: Vec<(usize, FormSlot)>,
    err: Option<XlError>,
}

#[derive(Clone, Copy, Default)]
struct FormSlot {
    sum: f64,
    err: Option<XlError>,
    ovf: bool,
}
impl FormSlot {
    fn add(&mut self, v: &Value) {
        match v {
            Value::Number(x) => {
                self.sum = sx_snap(*x, self.sum + x);
                self.ovf |= !self.sum.is_finite();
            }
            Value::Error(e) => self.err = Some(*e),
            _ => {}
        }
    }

    fn merge(&mut self, o: &FormSlot) {
        if o.ovf {
            self.ovf = true;
        } else if let Some(e) = o.err {
            self.err = Some(e);
        } else {
            self.sum += o.sum;
            self.ovf |= !self.sum.is_finite();
        }
    }
}

#[derive(Clone, Debug)]
struct SxBuf {
    fresh: bool,

    nums: u32,

    all: u32,

    err: Option<XlError>,
    sum: f64,
    max: f64,
    min: f64,
    prod: f64,
    sq: f64,

    adj: f64,
}
impl SxBuf {
    const SUM: u32 = 1;
    const NUMS: u32 = 2;
    const MAX: u32 = 8;
    const MIN: u32 = 0x10;
    const PROD: u32 = 0x20;
    const SQ: u32 = 0x40;

    fn new() -> SxBuf {
        SxBuf {
            fresh: true,
            nums: 0,
            all: 0,
            err: None,
            sum: 0.0,
            max: 0.0,
            min: 0.0,
            prod: 0.0,
            sq: 0.0,
            adj: 0.0,
        }
    }

    fn mask(func: Func) -> u32 {
        match func {
            xlcalc_model::workbook::pivot_data::Func::Sum => SxBuf::SUM,
            xlcalc_model::workbook::pivot_data::Func::Count => 4,
            xlcalc_model::workbook::pivot_data::Func::Average => SxBuf::SUM | SxBuf::NUMS,
            xlcalc_model::workbook::pivot_data::Func::Max => SxBuf::MAX,
            xlcalc_model::workbook::pivot_data::Func::Min => SxBuf::MIN,
            xlcalc_model::workbook::pivot_data::Func::Product => SxBuf::PROD,
            xlcalc_model::workbook::pivot_data::Func::CountNums => SxBuf::NUMS,
            xlcalc_model::workbook::pivot_data::Func::StdDev
            | xlcalc_model::workbook::pivot_data::Func::StdDevP
            | xlcalc_model::workbook::pivot_data::Func::Var
            | xlcalc_model::workbook::pivot_data::Func::VarP => {
                SxBuf::SUM | SxBuf::NUMS | SxBuf::SQ
            }
        }
    }

    fn add(&mut self, v: &Value, mask: u32, gen: bool) {
        if matches!(v, Value::Blank) || self.err.is_some() {
            return;
        }
        let was_fresh = self.fresh;
        self.fresh = false;
        match v {
            Value::Error(e) if gen || mask & 0x79 != 0 => self.err = Some(*e),
            Value::Number(x) => {
                let x = *x;
                if gen && mask & (SxBuf::NUMS | 4) != 0 {
                    self.adj = self.adj + x - 1.0;
                }
                if mask & SxBuf::SUM != 0 {
                    self.sum = sx_snap(x, self.sum + x);
                }
                self.all += 1;
                if mask & SxBuf::NUMS != 0 {
                    self.nums += 1;
                }
                if mask & SxBuf::MAX != 0 {
                    self.max = sx_snap(x, if was_fresh { x } else { self.max.max(x) });
                }
                if mask & SxBuf::MIN != 0 {
                    self.min = sx_snap(x, if was_fresh { x } else { self.min.min(x) });
                }
                if mask & SxBuf::PROD != 0 {
                    self.prod = sx_snap(x, if was_fresh { x } else { self.prod * x });
                }
                if mask & SxBuf::SQ != 0 {
                    self.sq = sx_snap(
                        x,
                        xlcalc_core::x87::add(xlcalc_core::x87::mul(x, x), self.sq),
                    );
                }
            }
            _ => {
                self.all += 1;

                if was_fresh && mask & (SxBuf::MAX | SxBuf::MIN | SxBuf::PROD) != 0 {
                    self.fresh = true;
                }
            }
        }
    }

    fn merge(&mut self, o: &SxBuf, mask: u32) {
        if o.fresh || self.err.is_some() {
            return;
        }
        let was_fresh = self.fresh;
        self.fresh = false;
        if let Some(e) = o.err {
            self.err = Some(e);
            return;
        }
        if mask & SxBuf::SUM != 0 {
            self.sum += o.sum;
        }
        if mask & SxBuf::NUMS != 0 {
            self.nums += o.nums;
        }
        self.all += o.all;
        if mask & (SxBuf::NUMS | 4) != 0 {
            self.adj += o.adj;
        }
        if mask & SxBuf::MAX != 0 && (was_fresh || o.max > self.max) {
            self.max = o.max;
        }
        if mask & SxBuf::MIN != 0 && (was_fresh || o.min < self.min) {
            self.min = o.min;
        }
        if mask & SxBuf::PROD != 0 {
            self.prod = if was_fresh {
                o.prod
            } else {
                self.prod * o.prod
            };
        }
        if mask & SxBuf::SQ != 0 {
            self.sq = xlcalc_core::x87::add(self.sq, o.sq);
        }
    }

    fn get(&self, func: Func) -> Value {
        if let Some(e) = self.err {
            return Value::Error(e);
        }
        if self.all == 0 {
            return Value::Blank;
        }
        match func {
            xlcalc_model::workbook::pivot_data::Func::Sum => Value::Number(self.sum),
            xlcalc_model::workbook::pivot_data::Func::Count => {
                Value::Number(f64::from(self.all) + self.adj)
            }
            xlcalc_model::workbook::pivot_data::Func::CountNums => {
                Value::Number(f64::from(self.nums) + self.adj)
            }
            xlcalc_model::workbook::pivot_data::Func::Average if self.nums == 0 => {
                Value::Error(XlError::DIV0)
            }
            xlcalc_model::workbook::pivot_data::Func::Average => {
                Value::Number(self.sum / f64::from(self.nums))
            }
            xlcalc_model::workbook::pivot_data::Func::Max => Value::Number(self.max),
            xlcalc_model::workbook::pivot_data::Func::Min => Value::Number(self.min),
            xlcalc_model::workbook::pivot_data::Func::Product => Value::Number(self.prod),
            xlcalc_model::workbook::pivot_data::Func::StdDev
            | xlcalc_model::workbook::pivot_data::Func::Var
            | xlcalc_model::workbook::pivot_data::Func::StdDevP
            | xlcalc_model::workbook::pivot_data::Func::VarP => {
                let pop = matches!(
                    func,
                    xlcalc_model::workbook::pivot_data::Func::StdDevP
                        | xlcalc_model::workbook::pivot_data::Func::VarP
                );
                if self.nums < if pop { 1 } else { 2 } {
                    return Value::Error(XlError::DIV0);
                }
                let var = pivot_var_sq(f64::from(self.nums), self.sum, self.sq, !pop);
                if matches!(
                    func,
                    xlcalc_model::workbook::pivot_data::Func::StdDev
                        | xlcalc_model::workbook::pivot_data::Func::StdDevP
                ) {
                    Value::Number(xlcalc_core::x87::sqrt(var))
                } else {
                    Value::Number(var)
                }
            }
        }
    }
}

#[derive(Clone, Debug)]
struct Line {
    labels: Vec<Option<Value>>,

    keys: Vec<(usize, u32)>,

    data: Option<usize>,

    values: bool,

    func: Option<Func>,

    depth: u8,

    kind: u16,

    top: bool,
}
struct Ctx<'a> {
    t: &'a PivotTable,
    c: &'a PivotCache,

    live: Vec<usize>,

    live_exist: Vec<usize>,

    scratch: std::cell::OnceCell<ScratchBook>,

    hide: Hide,

    sorted: std::cell::OnceCell<Vec<usize>>,

    gens: std::cell::OnceCell<Vec<GenRec>>,
}

struct GenRec {
    idx: Vec<u32>,
    src: usize,
    val: Value,

    pass: bool,
}

enum GenState {
    Busy,
    Done(Value),
}
impl<'a> Ctx<'a> {
    fn new(
        t: &'a PivotTable,
        c: &'a PivotCache,
        hide: Hide,
        live: Vec<usize>,
        live_exist: Vec<usize>,
    ) -> Ctx<'a> {
        Ctx {
            t,
            c,
            live,
            live_exist,
            scratch: Default::default(),
            hide,
            sorted: Default::default(),
            gens: Default::default(),
        }
    }

    fn of(t: &'a PivotTable, c: &'a PivotCache) -> Ctx<'a> {
        let hide = effective_hidden(t, c);
        let live: Vec<usize> = pass_hidden(c, &hide.all)
            .into_iter()
            .filter(|&r| !hide.hides_record(c, r))
            .collect();
        let live_exist = pass_hidden(c, &hide.hard);
        Ctx::new(t, c, hide, live, live_exist)
    }
}
impl Ctx<'_> {
    fn repeats(&self, a: Ax, is_row: bool) -> bool {
        (!is_row
            || match a {
                xlcalc_model::workbook::pivot_data::Ax::Field(f) => {
                    self.t.eff_form(f) != xlcalc_model::workbook::pivot_data::Form::Compact
                }
                xlcalc_model::workbook::pivot_data::Ax::Values => {
                    self.t.form != xlcalc_model::workbook::pivot_data::Form::Compact
                }
            })
            && match a {
                xlcalc_model::workbook::pivot_data::Ax::Field(f) => {
                    self.t.repeat_all || self.t.fields[f].repeat
                }
                xlcalc_model::workbook::pivot_data::Ax::Values => false,
            }
    }

    fn calc(&self, field: usize, keys: &[(usize, u32)]) -> Value {
        let recs = self.ordered_recs(keys);
        let mut fields = Vec::new();
        self.form_fields(field, &mut fields, 0);
        let buf = self.form_buf(field, &fields, keys, &recs);
        if let Some(e) = buf.err {
            return Value::Error(e);
        }
        match self.form_eval(field, &buf, 0) {
            Value::Number(_) if recs.is_empty() && self.t.data.len() < 2 => Value::Blank,
            v => v,
        }
    }

    fn form_fields(&self, field: usize, out: &mut Vec<usize>, depth: u8) {
        let Some(formula) = &self.c.fields[field].formula else {
            return;
        };
        if depth > 8 {
            return;
        }
        map_idents(formula, |name| {
            let f = self
                .c
                .fields
                .iter()
                .position(|f| f.name.eq_ignore_ascii_case(name))?;
            if self.c.fields[f].formula.is_some() {
                self.form_fields(f, out, depth + 1);
            } else if !out.contains(&f) {
                out.push(f);
            }
            Some(String::new())
        });
    }

    fn form_eval(&self, field: usize, buf: &FormBuf, depth: u8) -> Value {
        let Some(formula) = &self.c.fields[field].formula else {
            return Value::Blank;
        };
        if depth > 8 {
            return Value::Error(XlError::REF);
        }
        let text = map_idents(formula, |name| {
            let f = self
                .c
                .fields
                .iter()
                .position(|f| f.name.eq_ignore_ascii_case(name))?;
            if self.c.fields[f].formula.is_some() {
                return Some(match self.form_eval(f, buf, depth + 1) {
                    Value::Number(x) => exact_literal(x),
                    Value::Error(e) => e.as_str().to_string(),
                    _ => XlError::VALUE.as_str().to_string(),
                });
            }
            let slot = buf
                .slots
                .iter()
                .find(|s| s.0 == f)
                .map_or_else(FormSlot::default, |s| s.1);
            Some(if slot.ovf {
                XlError::NUM.as_str().to_string()
            } else if let Some(e) = slot.err {
                e.as_str().to_string()
            } else {
                exact_literal(slot.sum)
            })
        });
        let Some(text) = text else {
            return Value::Error(XlError::VALUE);
        };
        let wb = self.scratch.get_or_init(ScratchBook::new);
        let at = CellAddr::new(wb.model.active_sheet(), 0, 0);
        match wb.book().cfv_eval(&text, at, at) {
            Value::Number(n) => Value::Number(n),
            Value::Error(e) => Value::Error(e),
            _ => Value::Error(XlError::VALUE),
        }
    }

    fn form_buf(
        &self,
        field: usize,
        fields: &[usize],
        keys: &[(usize, u32)],
        recs: &[usize],
    ) -> FormBuf {
        let new = || FormBuf {
            slots: fields.iter().map(|&f| (f, FormSlot::default())).collect(),
            err: None,
        };
        let feed = |buf: &mut FormBuf, cell: &[usize], _mask: u32| {
            for &r in cell {
                for (f, slot) in &mut buf.slots {
                    slot.add(self.rv(r, *f));
                }
            }
        };
        if self.leaf_cell(keys) {
            let mut buf = new();
            feed(&mut buf, recs, 0);
            return buf;
        }
        let merge = |buf: &mut FormBuf, o: &FormBuf, _mask: u32| {
            if buf.err.is_some() {
                return;
            }
            let line = o
                .err
                .map_or_else(|| self.form_eval(field, o, 0), Value::Error);
            if let Value::Error(e) = line {
                buf.err = Some(e);
                return;
            }
            for (s, t) in buf.slots.iter_mut().zip(&o.slots) {
                s.1.merge(&t.1);
            }
        };
        self.accumulate(keys, recs, new, feed, merge)
    }

    fn agg(&self, d: usize, keys: &[(usize, u32)]) -> Value {
        let df = &self.t.data[d];
        if self.c.fields[df.src].formula.is_some() {
            return self.calc(df.src, keys);
        }
        self.agg_func(df.func, d, keys)
    }

    fn ix(&self, r: usize, f: usize) -> u32 {
        let n = self.c.records.len();
        if r < n {
            self.c.idx[r][f]
        } else {
            self.gens()[r - n].idx[f]
        }
    }

    fn rv(&self, r: usize, f: usize) -> &Value {
        let n = self.c.records.len();
        if r < n {
            &self.c.records[r][f]
        } else {
            let g = &self.gens()[r - n];
            if g.src == f {
                &g.val
            } else {
                &Value::Blank
            }
        }
    }

    fn is_gen(&self, r: usize) -> bool {
        r >= self.c.records.len()
    }

    fn agg_recs(&self, func: Func, src: usize, recs: &[usize]) -> Value {
        let vals: Vec<&Value> = recs.iter().map(|&r| self.rv(r, src)).collect();
        let base = aggregate(func, &vals);
        if !matches!(
            func,
            xlcalc_model::workbook::pivot_data::Func::Count
                | xlcalc_model::workbook::pivot_data::Func::CountNums
        ) {
            return base;
        }
        let mut adj = 0.0;
        for &r in recs.iter().filter(|&&r| self.is_gen(r)) {
            match self.rv(r, src) {
                Value::Number(v) => adj = adj + v - 1.0,
                Value::Error(e) => return Value::Error(*e),
                _ => {}
            }
        }
        match base {
            Value::Number(n) if adj != 0.0 => Value::Number(n + adj),
            v => v,
        }
    }

    fn gens(&self) -> &[GenRec] {
        self.gens.get_or_init(|| self.generate())
    }

    fn generate(&self) -> Vec<GenRec> {
        let nf = self.c.fields.len().min(self.t.fields.len());
        let ncalc_of = |f: usize| self.t.fields[f].calc_items.len();
        let mut env: Vec<usize> = (0..nf)
            .filter(|&f| {
                matches!(
                    self.t.fields[f].orient,
                    xlcalc_model::workbook::pivot_data::Orient::Row
                        | xlcalc_model::workbook::pivot_data::Orient::Column
                )
            })
            .collect();
        let ncalc = env.iter().filter(|&&f| ncalc_of(f) > 0).count();
        if ncalc == 0 {
            return Vec::new();
        }
        for i in 0..ncalc {
            if ncalc_of(env[i]) == 0 {
                if let Some(j) = (ncalc..env.len()).find(|&j| ncalc_of(env[j]) > 0) {
                    env.swap(i, j);
                }
            }
        }

        let mut marked = vec![false; nf];
        fn mark(c: &PivotCache, f: usize, marked: &mut [bool], depth: u8) {
            match &c.fields[f].formula {
                None => {
                    if let Some(m) = marked.get_mut(f) {
                        *m = true;
                    }
                }
                Some(formula) if depth < 8 => {
                    let _ = subst_fields(c, formula, |g| {
                        mark(c, g, marked, depth + 1);
                        Some(0.0)
                    });
                }
                Some(_) => {}
            }
        }
        for d in &self.t.data {
            if d.src < nf {
                mark(self.c, d.src, &mut marked, 0);
            }
        }
        let targets: Vec<(usize, Func)> = (0..nf)
            .filter(|&f| {
                marked[f]
                    && self.c.fields[f].formula.is_none()
                    && !matches!(
                        self.t.fields[f].orient,
                        xlcalc_model::workbook::pivot_data::Orient::Row
                            | xlcalc_model::workbook::pivot_data::Orient::Column
                            | xlcalc_model::workbook::pivot_data::Orient::Page
                    )
            })
            .map(|f| {
                let func = self
                    .t
                    .data
                    .iter()
                    .find(|d| d.src == f)
                    .map_or(xlcalc_model::workbook::pivot_data::Func::Sum, |d| d.func);
                (f, func)
            })
            .collect();

        let mut pass = vec![false; self.c.records.len()];
        for &r in &self.live {
            pass[r] = true;
        }
        let src_recs = partition((0..self.c.records.len()).collect(), |r| pass[r]);
        let mut combos: Vec<Vec<u32>> = Vec::new();
        let mut cur = vec![0u32; env.len()];
        self.combos(&env, 0, ncalc as i64, &mut cur, &mut combos);
        let mut base = vec![u32::MAX; self.c.fields.len()];
        for &f in &self.t.pages {
            if let Some(it) = self.t.fields.get(f).and_then(|pf| pf.page_item) {
                base[f] = it;
            }
        }
        let mut out: Vec<GenRec> = Vec::new();
        for &(src, func) in &targets {
            let mut memo: std::collections::HashMap<Vec<u32>, GenState> = Default::default();
            let mut order: Vec<Vec<u32>> = Vec::new();
            let g = GenEval {
                cx: self,
                env: &env,
                src,
                func,
                src_recs: &src_recs,
            };
            for combo in &combos {
                let _ = g.eval(combo, &mut memo, &mut order);
            }
            for combo in order {
                let Some(GenState::Done(val)) = memo.get(&combo) else {
                    continue;
                };
                if matches!(val, Value::Blank) {
                    continue;
                }
                let mut idx = base.clone();
                for (k, &f) in env.iter().enumerate() {
                    idx[f] = combo[k];
                }
                let pass =
                    idx.iter().enumerate().all(|(f, &it)| {
                        it == u32::MAX || !self.hide.all[f].contains(&(it as usize))
                    }) && !self.hide.hides_items(&idx);
                out.push(GenRec {
                    idx,
                    src,
                    val: val.clone(),
                    pass,
                });
            }
        }
        out
    }

    fn combos(
        &self,
        env: &[usize],
        level: usize,
        budget: i64,
        cur: &mut Vec<u32>,
        out: &mut Vec<Vec<u32>>,
    ) {
        if budget == 0 {
            return;
        }
        if level == env.len() {
            out.push(cur.clone());
            return;
        }
        let f = env[level];
        let nreal = self.c.fields[f].items.len();
        let n = nreal + self.t.fields[f].calc_items.len();
        for it in (0..n).rev() {
            cur[level] = it as u32;
            let b = if it >= nreal { -1 } else { budget - 1 };
            self.combos(env, level + 1, b, cur, out);
        }
    }
}

struct GenEval<'c, 'a> {
    cx: &'c Ctx<'a>,
    env: &'c [usize],
    src: usize,
    func: Func,
    src_recs: &'c [usize],
}
impl GenEval<'_, '_> {
    fn eval(
        &self,
        combo: &[u32],
        memo: &mut std::collections::HashMap<Vec<u32>, GenState>,
        order: &mut Vec<Vec<u32>>,
    ) -> Result<Value, ()> {
        match memo.get(combo) {
            Some(GenState::Done(v)) => return Ok(v.clone()),
            Some(GenState::Busy) => return Err(()),
            None => {}
        }
        let cx = self.cx;

        let Some((pos, ci)) = self
            .env
            .iter()
            .enumerate()
            .filter_map(|(k, &f)| {
                let n = cx.c.fields[f].items.len();
                let ci = cx.t.fields[f]
                    .calc_items
                    .get((combo[k] as usize).checked_sub(n)?)?;
                Some((k, ci))
            })
            .max_by_key(|(_, ci)| ci.seq)
        else {
            return Ok(Value::Blank);
        };
        memo.insert(combo.to_vec(), GenState::Busy);
        let val = if ci.formula.trim().is_empty() {
            Ok(Value::Blank)
        } else {
            self.formula(combo, pos, &ci.formula, memo, order)
        };
        let done = match &val {
            Ok(v) => v.clone(),
            Err(()) => Value::Error(XlError::REF),
        };
        memo.insert(combo.to_vec(), GenState::Done(done));
        order.push(combo.to_vec());
        val
    }

    fn formula(
        &self,
        combo: &[u32],
        pos: usize,
        formula: &str,
        memo: &mut std::collections::HashMap<Vec<u32>, GenState>,
        order: &mut Vec<Vec<u32>>,
    ) -> Result<Value, ()> {
        let cx = self.cx;
        let f = self.env[pos];
        let n = cx.c.fields[f].items.len();
        let mut cycle = false;
        let text = map_idents(formula, |name| {
            let target = cx.c.fields[f]
                .items
                .iter()
                .position(|x| x.label.eq_ignore_ascii_case(name))
                .or_else(|| {
                    cx.t.fields[f]
                        .calc_items
                        .iter()
                        .position(|x| x.name.eq_ignore_ascii_case(name))
                        .map(|j| n + j)
                });
            let Some(target) = target else {
                return Some(XlError::NAME.as_str().to_string());
            };
            let mut at = combo.to_vec();
            at[pos] = target as u32;
            let v = self.operand(&at, memo, order);
            Some(match v {
                Ok(Value::Number(x)) => exact_literal(x),
                Ok(Value::Error(e)) => e.as_str().to_string(),
                Ok(_) => exact_literal(0.0),
                Err(()) => {
                    cycle = true;
                    XlError::REF.as_str().to_string()
                }
            })
        });
        if cycle {
            return Err(());
        }
        let Some(text) = text else {
            return Ok(Value::Error(XlError::VALUE));
        };
        let wb = cx.scratch.get_or_init(ScratchBook::new);
        let at = CellAddr::new(wb.model.active_sheet(), 0, 0);
        Ok(match wb.book().cfv_eval(&text, at, at) {
            Value::Number(x) => Value::Number(x),
            Value::Error(e) => Value::Error(e),
            _ => Value::Error(XlError::VALUE),
        })
    }

    fn operand(
        &self,
        at: &[u32],
        memo: &mut std::collections::HashMap<Vec<u32>, GenState>,
        order: &mut Vec<Vec<u32>>,
    ) -> Result<Value, ()> {
        let cx = self.cx;
        let on_calc = self
            .env
            .iter()
            .enumerate()
            .any(|(k, &f)| at[k] as usize >= cx.c.fields[f].items.len());
        let v = if on_calc {
            let v = self.eval(at, memo, order)?;
            if matches!(v, Value::Blank) {
                Value::Blank
            } else {
                let r = [&v];
                let base = aggregate(self.func, &r);
                match (self.func, &v, base) {
                    (
                        xlcalc_model::workbook::pivot_data::Func::Count
                        | xlcalc_model::workbook::pivot_data::Func::CountNums,
                        Value::Number(x),
                        _,
                    ) => Value::Number(*x),
                    (
                        xlcalc_model::workbook::pivot_data::Func::Count
                        | xlcalc_model::workbook::pivot_data::Func::CountNums,
                        Value::Error(e),
                        _,
                    ) => Value::Error(*e),
                    (_, _, b) => b,
                }
            }
        } else {
            let recs: Vec<&Value> = self
                .src_recs
                .iter()
                .filter(|&&r| {
                    self.env
                        .iter()
                        .enumerate()
                        .all(|(k, &f)| cx.c.idx[r][f] == at[k])
                })
                .map(|&r| &cx.c.records[r][self.src])
                .collect();
            aggregate(self.func, &recs)
        };
        Ok(v)
    }
}
impl Ctx<'_> {
    fn detail_recs(&self, keys: &[(usize, u32)]) -> Vec<usize> {
        let mut live = vec![false; self.c.records.len()];
        for &r in &self.live {
            live[r] = true;
        }
        let hit = |r: usize| live[r] && keys.iter().all(|&(f, i)| self.c.idx[r][f] == i);
        let mut arr = partition((0..self.c.records.len()).collect(), hit);
        let (rows, cols) = self.axis_fields();
        let open = |fs: &[usize]| -> Vec<usize> {
            fs.iter()
                .rev()
                .copied()
                .filter(|f| !keys.iter().any(|k| k.0 == *f))
                .collect()
        };
        let order: Vec<usize> = open(&rows).into_iter().chain(open(&cols)).collect();
        let rank = self.ranks(&order);
        arr.sort_by_cached_key(|&r| {
            order
                .iter()
                .zip(&rank)
                .map(|(&f, rk)| {
                    rk.get(self.c.idx[r][f] as usize)
                        .copied()
                        .unwrap_or(u32::MAX)
                })
                .collect::<Vec<u32>>()
        });
        arr
    }

    fn ranks(&self, order: &[usize]) -> Vec<Vec<u32>> {
        order
            .iter()
            .map(|&f| {
                let n = self.c.fields[f].items.len() + self.t.fields[f].calc_items.len();
                let mut rank = vec![u32::MAX; n + 1];
                let mut order = display_order(self.t, self.c, f);
                if matches!(
                    self.t.fields[f].sort,
                    xlcalc_model::workbook::pivot_data::Sort::Name(_)
                ) {
                    let shown = self.children(f, &[]);
                    order.retain(|i| !shown.contains(i));
                    order.splice(0..0, shown);
                }
                for (pos, i) in order.into_iter().enumerate() {
                    if let Some(x) = rank.get_mut(i as usize) {
                        *x = pos as u32;
                    }
                }
                rank
            })
            .collect()
    }

    fn axis_fields(&self) -> (Vec<usize>, Vec<usize>) {
        let (rax, cax) = self.t.axes();
        let fields = |ax: &[Ax]| -> Vec<usize> {
            ax.iter()
                .filter_map(|a| match a {
                    xlcalc_model::workbook::pivot_data::Ax::Field(f) => Some(*f),
                    xlcalc_model::workbook::pivot_data::Ax::Values => None,
                })
                .collect()
        };
        (fields(&rax), fields(&cax))
    }

    fn line_key(&self, r: usize, fields: &[usize], ax: &[Ax]) -> Vec<u32> {
        let mut k = Vec::with_capacity(fields.len());
        for &f in fields {
            let it = self.ix(r, f);
            k.push(it);
            if self.collapses(f, it, ax) {
                break;
            }
        }
        k
    }

    fn collapses(&self, f: usize, it: u32, ax: &[Ax]) -> bool {
        self.t.fields[f].collapsed.contains(&it)
            && ax
                .iter()
                .position(|a| *a == xlcalc_model::workbook::pivot_data::Ax::Field(f))
                .is_some_and(|p| {
                    !ax[p + 1..].contains(&xlcalc_model::workbook::pivot_data::Ax::Values)
                })
    }

    fn sorted_recs(&self) -> &[usize] {
        self.sorted.get_or_init(|| {
            let mut pass = vec![false; self.c.records.len()];
            for &r in &self.live {
                pass[r] = true;
            }
            let n = self.c.records.len();
            let mut arr = partition((0..n).collect(), |r| pass[r]);

            let gens = self.gens();
            arr.extend(n..n + gens.len());
            let mut arr = partition(arr, |r| r < n || gens[r - n].pass);
            let (rax, cax) = self.t.axes();
            let (rows, cols) = self.axis_fields();
            let order: Vec<usize> = rows.iter().chain(cols.iter()).copied().collect();
            let rank = self.ranks(&order);
            let pos = |f: usize| order.iter().position(|&g| g == f).unwrap_or(0);
            arr.sort_by_cached_key(|&r| {
                let mut k: Vec<u32> = Vec::with_capacity(order.len());
                for (fs, ax) in [(&rows, &rax), (&cols, &cax)] {
                    let line = self.line_key(r, fs, ax);
                    for (n, &f) in fs.iter().enumerate() {
                        k.push(match line.get(n) {
                            Some(&it) => rank[pos(f)].get(it as usize).copied().unwrap_or(u32::MAX),
                            None => 0,
                        });
                    }
                }
                k
            });
            arr
        })
    }

    fn ordered_recs(&self, keys: &[(usize, u32)]) -> Vec<usize> {
        self.sorted_recs()
            .iter()
            .copied()
            .filter(|&r| keys.iter().all(|&(f, i)| self.ix(r, f) == i))
            .collect()
    }

    fn entry_mask(&self, fields: &[usize], other: &[usize], keys: &[(usize, u32)]) -> u32 {
        let custom = |f: usize| {
            self.t.fields[f]
                .custom
                .iter()
                .fold(0, |m, &ix| m | SxBuf::mask(sub_func(ix).0))
        };
        let level = fields.iter().rposition(|f| keys.iter().any(|k| k.0 == *f));
        match level.map(|l| fields[l]) {
            Some(f) if !self.t.fields[f].custom.is_empty() => custom(f),
            _ => {
                self.t.data.iter().fold(0, |m, d| m | SxBuf::mask(d.func))
                    | other.iter().fold(0, |m, &f| m | custom(f))
            }
        }
    }

    fn cells_feed_totals(&self) -> bool {
        let (rows, cols) = self.axis_fields();
        let custom_ok = |fs: &[usize]| {
            fs.iter().enumerate().all(|(n, &f)| {
                let custom = &self.t.fields[f].custom;
                if n + 1 == fs.len() {
                    custom.is_empty()
                } else {
                    custom.iter().all(|&ix| {
                        matches!(
                            sub_func(ix).0,
                            xlcalc_model::workbook::pivot_data::Func::Sum
                        )
                    })
                }
            })
        };
        self.t
            .data
            .iter()
            .all(|d| matches!(d.func, xlcalc_model::workbook::pivot_data::Func::Sum))
            && custom_ok(&rows)
            && custom_ok(&cols)
    }

    fn agg_func(&self, func: Func, d: usize, keys: &[(usize, u32)]) -> Value {
        let src = self.t.data[d].src;
        let dfunc = self.t.data[d].func;
        let recs = self.ordered_recs(keys);
        if self.leaf_cell(keys) {
            return self.agg_recs(func, src, &recs);
        }
        let cells_feed = self.cells_feed_totals();

        let feed = |buf: &mut SxBuf, cell: &[usize], mask: u32| {
            if cells_feed {
                buf.add(&self.agg_recs(dfunc, src, cell), mask, false);
                return;
            }
            for &r in cell {
                let v = self.rv(r, src);
                let gen = self.is_gen(r);
                buf.add(v, mask, gen);
                if matches!(v, Value::Error(_))
                    && (gen
                        || !matches!(
                            dfunc,
                            xlcalc_model::workbook::pivot_data::Func::Count
                                | xlcalc_model::workbook::pivot_data::Func::CountNums
                        ))
                {
                    break;
                }
            }
        };
        self.accumulate(keys, &recs, SxBuf::new, feed, SxBuf::merge)
            .get(func)
    }

    fn leaf_cell(&self, keys: &[(usize, u32)]) -> bool {
        let (rax, cax) = self.t.axes();
        let (rows, cols) = self.axis_fields();
        self.is_leaf(keys, &rows, &rax) && self.is_leaf(keys, &cols, &cax)
    }

    fn is_leaf(&self, keys: &[(usize, u32)], fs: &[usize], ax: &[Ax]) -> bool {
        fs.iter().all(|f| keys.iter().any(|k| k.0 == *f))
            || fs.iter().rev().find_map(|f| {
                keys.iter()
                    .find(|k| k.0 == *f)
                    .map(|k| self.collapses(*f, k.1, ax))
            }) == Some(true)
    }

    fn accumulate<B>(
        &self,
        keys: &[(usize, u32)],
        recs: &[usize],
        new: impl Fn() -> B,
        feed: impl Fn(&mut B, &[usize], u32),
        merge: impl Fn(&mut B, &B, u32),
    ) -> B {
        let (rax, cax) = self.t.axes();
        let (rows, cols) = self.axis_fields();
        let (r_leaf, c_leaf) = (
            self.is_leaf(keys, &rows, &rax),
            self.is_leaf(keys, &cols, &cax),
        );

        let mut lines: Vec<Vec<&[usize]>> = Vec::new();
        let mut i = 0;
        while i < recs.len() {
            let rk = self.line_key(recs[i], &rows, &rax);
            let mut cells: Vec<&[usize]> = Vec::new();
            while i < recs.len() && self.line_key(recs[i], &rows, &rax) == rk {
                let ck = self.line_key(recs[i], &cols, &cax);
                let start = i;
                while i < recs.len()
                    && self.line_key(recs[i], &rows, &rax) == rk
                    && self.line_key(recs[i], &cols, &cax) == ck
                {
                    i += 1;
                }
                cells.push(&recs[start..i]);
            }
            lines.push(cells);
        }
        let row_mask = self.entry_mask(&rows, &cols, keys);
        let col_mask = self.entry_mask(&cols, &rows, keys);
        let mut buf = new();
        if r_leaf || c_leaf {
            let mask = if r_leaf { col_mask } else { row_mask };
            for cell in lines.iter().flatten() {
                feed(&mut buf, cell, mask);
            }
        } else {
            for line in &lines {
                let mut sub = new();
                for cell in line {
                    feed(&mut sub, cell, col_mask);
                }
                merge(&mut buf, &sub, row_mask);
            }
        }
        buf
    }

    fn children(&self, field: usize, keys: &[(usize, u32)]) -> Vec<u32> {
        let mut seen: Vec<u32> = Vec::new();
        for &r in &self.live_exist {
            if keys.iter().all(|&(f, i)| self.c.idx[r][f] == i) {
                let it = self.c.idx[r][field];
                if !seen.contains(&it) && !self.hide.hidden_under(field, it as usize, keys) {
                    seen.push(it);
                }
            }
        }
        seen.sort_unstable();
        let nreal = self.c.fields[field].items.len();

        let other = match self.t.fields[field].orient {
            xlcalc_model::workbook::pivot_data::Orient::Row => {
                Some(xlcalc_model::workbook::pivot_data::Orient::Column)
            }
            xlcalc_model::workbook::pivot_data::Orient::Column => {
                Some(xlcalc_model::workbook::pivot_data::Orient::Row)
            }
            _ => None,
        };
        let calc_beside = self.t.fields.iter().enumerate().any(|(g, pf)| {
            g != field
                && Some(pf.orient) == other
                && (0..pf.calc_items.len())
                    .any(|j| !self.hide.all[g].contains(&(self.c.fields[g].items.len() + j)))
        });
        let under_calc = keys
            .iter()
            .any(|&(f, i)| i as usize >= self.c.fields[f].items.len());
        if under_calc || calc_beside || self.t.fields[field].show_all {
            seen = (0..nreal as u32)
                .filter(|&i| !self.hide.all[field].contains(&(i as usize)))
                .collect();
        }
        let calc_items: Vec<u32> = (0..self.t.fields[field].calc_items.len())
            .map(|j| (nreal + j) as u32)
            .filter(|&i| !self.hide.all[field].contains(&(i as usize)) && !under_calc)
            .collect();
        let placed = matches!(
            self.t.fields[field].sort,
            xlcalc_model::workbook::pivot_data::Sort::Manual
        ) && self.t.fields[field].manual.is_some();

        let sorted = matches!(
            self.t.fields[field].sort,
            xlcalc_model::workbook::pivot_data::Sort::Data(..)
                | xlcalc_model::workbook::pivot_data::Sort::Name(_)
        );
        if placed || sorted {
            seen.extend(calc_items.iter().copied());
        }
        match self.t.fields[field].sort {
            xlcalc_model::workbook::pivot_data::Sort::Manual => {
                if let Some(m) = &self.t.fields[field].manual {
                    let pos = |i: u32| m.iter().position(|x| *x == i).unwrap_or(usize::MAX);
                    seen.sort_by_key(|i| pos(*i));
                }
            }
            xlcalc_model::workbook::pivot_data::Sort::Name(desc) => {
                let cap = |i: u32| {
                    if self.t.fields[field].item_caps.is_empty() && (i as usize) < nreal {
                        self.c.fields[field].items[i as usize].clone()
                    } else {
                        let text = self.label(field, i).1;
                        Item {
                            value: Value::text(text.as_str()),
                            label: text,
                            date: false,
                        }
                    }
                };
                seen.sort_by(|a, b| item_order(&cap(*a), &cap(*b)));
                if desc {
                    seen.reverse();
                }
            }
            xlcalc_model::workbook::pivot_data::Sort::Data(desc, d) => {
                let mut v: Vec<(u32, Value)> = seen
                    .iter()
                    .map(|&it| {
                        let mut ks = keys.to_vec();
                        ks.push((field, it));
                        (it, self.agg(d, &ks))
                    })
                    .collect();
                let hi = v.len() as isize - 1;
                qsort_item_group(&mut v, 0, hi, !desc);
                seen = v.into_iter().map(|x| x.0).collect();
            }
        }
        if !placed && !sorted {
            seen.extend(calc_items);
        }
        seen
    }

    fn label(&self, field: usize, item: u32) -> (Value, String) {
        let nreal = self.c.fields[field].items.len();
        if item as usize >= nreal {
            let name = self.t.fields[field].calc_items[item as usize - nreal]
                .name
                .clone();
            return (Value::text(name.as_str()), name);
        }
        if let Some((_, cap)) = self.t.fields[field].item_caps.iter().find(|x| x.0 == item) {
            return (Value::text(cap.as_str()), cap.clone());
        }
        let it = &self.c.fields[field].items[item as usize];
        match &it.value {
            Value::Blank => (Value::text("(blank)"), "(blank)".to_string()),
            Value::Text(t) if t.is_empty() => (Value::text("(blank)"), "(blank)".to_string()),
            Value::Number(_) => (it.value.clone(), it.label.clone()),
            _ => (Value::text(it.label.as_str()), it.label.clone()),
        }
    }

    fn lines(&self, ax: &[Ax], is_row: bool) -> Vec<Line> {
        let mut out = Vec::new();
        if ax.is_empty() {
            out.push(Line {
                labels: Vec::new(),
                keys: Vec::new(),
                data: None,
                values: true,
                func: None,
                depth: 0,
                kind: xlcalc_model::workbook::pivot_data::DATA,
                top: false,
            });
            return out;
        }
        let mut st = Walk {
            ax,
            is_row,
            keys: Vec::new(),
            cur: vec![None; ax.len()],
            out: &mut out,
        };
        self.walk(&mut st, 0, None);

        if let (true, true, Some(xlcalc_model::workbook::pivot_data::Ax::Field(f))) =
            (is_row, ax.len() >= 2, ax.last())
        {
            let level = ax.len() - 1;

            let value_filtered = self.t.fields[*f]
                .filter
                .as_ref()
                .is_some_and(|flt| flt.kind <= 14);

            let items: Vec<u32> = if value_filtered || st.out.is_empty() {
                Vec::new()
            } else {
                let mut v = self.children(*f, &[]);
                let n = self.c.fields[*f].items.len() as u32;
                let rest: Vec<u32> = (0..n)
                    .filter(|i| !v.contains(i) && !self.hide.all[*f].contains(&(*i as usize)))
                    .collect();
                v.extend(rest);
                v
            };
            for i in items {
                let (_, text) = self.label(*f, i);
                for &ix in &self.t.fields[*f].custom {
                    let (func, name) = sub_func(ix);
                    let mut sl = vec![None; ax.len()];
                    sl[level] = Some(Value::text(format!("{text} {name}")));
                    st.out.push(Line {
                        labels: sl,
                        keys: vec![(*f, i)],
                        data: None,
                        values: true,
                        func: Some(func),
                        depth: ax.len() as u8,
                        kind: u16::from(ix),
                        top: false,
                    });
                }
            }
        }
        out
    }

    fn walk(&self, st: &mut Walk, level: usize, data: Option<usize>) {
        let ax = st.ax;
        let tabular = match ax[level] {
            xlcalc_model::workbook::pivot_data::Ax::Field(f) => {
                self.t.eff_form(f) == xlcalc_model::workbook::pivot_data::Form::Tabular
            }
            xlcalc_model::workbook::pivot_data::Ax::Values => {
                self.t.form == xlcalc_model::workbook::pivot_data::Form::Tabular
            }
        };
        let sub_top = match ax[level] {
            xlcalc_model::workbook::pivot_data::Ax::Field(f) => self.t.sub_at_top(f),
            xlcalc_model::workbook::pivot_data::Ax::Values => !tabular,
        };
        let last = level + 1 == ax.len();
        let children: Vec<(Option<u32>, Option<usize>, Value, String)> = match ax[level] {
            xlcalc_model::workbook::pivot_data::Ax::Values => (0..self.t.data.len())
                .map(|d| {
                    let c = self.t.data[d].caption.clone();
                    (None, Some(d), Value::text(c.as_str()), c)
                })
                .collect(),
            xlcalc_model::workbook::pivot_data::Ax::Field(f) => self
                .children(f, &st.keys)
                .into_iter()
                .map(|i| {
                    let (v, s) = self.label(f, i);
                    (Some(i), data, v, s)
                })
                .collect(),
        };
        for (item, d, lv, text) in children {
            st.cur[level] = Some(lv);
            for l in st.cur.iter_mut().skip(level + 1) {
                *l = None;
            }
            if let (Some(i), xlcalc_model::workbook::pivot_data::Ax::Field(f)) = (item, ax[level]) {
                st.keys.push((f, i));
            }
            let nodata = d.or(data);
            if last
                || (matches!((item, ax[level]), (Some(i), xlcalc_model::workbook::pivot_data::Ax::Field(f))
                    if self.t.fields[f].collapsed.contains(&i))
                    && !ax[level + 1..].contains(&xlcalc_model::workbook::pivot_data::Ax::Values))
            {
                st.out.push(Line {
                    labels: st.cur.clone(),
                    keys: st.keys.clone(),
                    data: nodata,
                    values: true,
                    func: None,
                    depth: (level + 1) as u8,
                    kind: xlcalc_model::workbook::pivot_data::DATA,
                    top: false,
                });
                for (k, l) in st.cur.iter_mut().enumerate().take(level + 1) {
                    if self.repeats(ax[k], st.is_row) {
                        continue;
                    }
                    *l = None;
                }
            } else {
                let next_values = ax[level + 1] == xlcalc_model::workbook::pivot_data::Ax::Values;
                let sub_on = match ax[level] {
                    xlcalc_model::workbook::pivot_data::Ax::Field(f) => self.t.fields[f].subtotals,
                    xlcalc_model::workbook::pivot_data::Ax::Values => false,
                };

                let deeper = ax[level + 1..]
                    .contains(&xlcalc_model::workbook::pivot_data::Ax::Values)
                    && !(next_values && level + 2 == ax.len());

                let header_ix =
                    (st.is_row && !tabular && !sub_on && !next_values && !deeper && sub_top)
                        .then(|| match ax[level] {
                            xlcalc_model::workbook::pivot_data::Ax::Field(f)
                                if self.t.fields[f].custom.len() == 1 =>
                            {
                                Some(self.t.fields[f].custom[0])
                            }
                            _ => None,
                        })
                        .flatten();
                let header_fn = header_ix.map(|ix| sub_func(ix).0);
                let top = st.is_row && !tabular;
                if top {
                    let values =
                        ((sub_on && sub_top) || header_fn.is_some()) && !next_values && !deeper;

                    let hidden_total = !values
                        && sub_top
                        && !next_values
                        && !deeper
                        && matches!(ax[level], xlcalc_model::workbook::pivot_data::Ax::Field(f) if !self.t.fields[f].custom.is_empty());
                    st.out.push(Line {
                        labels: st.cur.clone(),
                        keys: st.keys.clone(),
                        data: nodata,
                        values,
                        func: header_fn,
                        depth: (level + 1) as u8,
                        kind: match header_ix {
                            Some(ix) => u16::from(ix),
                            None if values || hidden_total => {
                                xlcalc_model::workbook::pivot_data::AUTO_SUB
                            }
                            None => xlcalc_model::workbook::pivot_data::NON_VALUE,
                        },
                        top: true,
                    });
                    for (k, l) in st.cur.iter_mut().enumerate().take(level + 1) {
                        if self.repeats(ax[k], st.is_row) {
                            continue;
                        }
                        *l = None;
                    }
                }
                self.walk(st, level + 1, nodata);
                if let xlcalc_model::workbook::pivot_data::Ax::Field(f) = ax[level] {
                    if !next_values && header_fn.is_none() {
                        for &ix in &self.t.fields[f].custom {
                            let (func, name) = sub_func(ix);
                            let mut sl = vec![None; ax.len()];
                            sl[level] = Some(Value::text(format!("{text} {name}")));
                            st.out.push(Line {
                                labels: sl,
                                keys: st.keys.clone(),
                                data: nodata,
                                values: true,
                                func: Some(func),
                                depth: (level + 1) as u8,
                                kind: u16::from(ix),
                                top: false,
                            });
                        }
                    }
                }
                if deeper && sub_on {
                    for (d, df) in self.t.data.iter().enumerate() {
                        let mut sl = vec![None; ax.len()];
                        sl[level] = Some(Value::text(format!("{text} {}", df.caption)));
                        st.out.push(Line {
                            labels: sl,
                            keys: st.keys.clone(),
                            data: Some(d),
                            values: true,
                            func: None,
                            depth: (level + 1) as u8,
                            kind: xlcalc_model::workbook::pivot_data::AUTO_SUB,
                            top: false,
                        });
                    }
                } else if !(top && sub_top)
                    && sub_on
                    && !next_values
                    && !matches!(ax[level], xlcalc_model::workbook::pivot_data::Ax::Values)
                {
                    let mut sl = vec![None; ax.len()];
                    for k in 0..level {
                        if self.repeats(ax[k], st.is_row) {
                            sl[k] = st.cur[k].clone();
                        }
                    }
                    sl[level] = Some(Value::text(format!("{text} Total")));
                    st.out.push(Line {
                        labels: sl,
                        keys: st.keys.clone(),
                        data: nodata,
                        values: !next_values,
                        func: None,
                        depth: (level + 1) as u8,
                        kind: xlcalc_model::workbook::pivot_data::AUTO_SUB,
                        top: false,
                    });
                }
                if st.is_row
                    && matches!(ax[level], xlcalc_model::workbook::pivot_data::Ax::Field(f) if self.t.fields[f].blank_line)
                {
                    st.out.push(Line {
                        labels: vec![None; ax.len()],
                        keys: Vec::new(),
                        data: None,
                        values: false,
                        func: None,
                        depth: 0,
                        kind: xlcalc_model::workbook::pivot_data::DATA,
                        top: false,
                    });
                }
            }
            if item.is_some() {
                st.keys.pop();
            }
        }
    }
}
struct Walk<'a> {
    ax: &'a [Ax],
    is_row: bool,
    keys: Vec<(usize, u32)>,
    cur: Vec<Option<Value>>,
    out: &'a mut Vec<Line>,
}

pub const DEFAULT_BASE: usize = 0;

pub fn default_group_step(start: f64, end: f64) -> f64 {
    let n = ((end - start) / 3.0).log10();
    if !n.is_finite() || n < -2147483648.0 {
        return 1.0;
    }
    let p = 10f64.powi(n.floor() as i32);
    if p.is_finite() && p != 0.0 {
        p
    } else {
        1.0
    }
}

fn qsort_item_group(v: &mut [(u32, Value)], mut lo: isize, mut hi: isize, asc: bool) {
    let is_err = |x: &Value| matches!(x, Value::Error(_));
    while lo < hi && lo >= 0 && hi >= 0 {
        v.swap(lo as usize, ((lo + hi) / 2) as usize);
        let mut last = lo;
        for i in lo + 1..=hi {
            let (p, e) = (&v[lo as usize].1, &v[i as usize].1);
            let before = if is_err(p) == is_err(e) {
                asc == (compare_pivot_values(p, e) > 0)
            } else {
                is_err(p)
            };
            if before {
                last += 1;
                v.swap(last as usize, i as usize);
            }
        }
        v.swap(lo as usize, last as usize);
        if hi - last < last - lo {
            qsort_item_group(v, last + 1, hi, asc);
            hi = last - 1;
        } else {
            qsort_item_group(v, lo, last - 1, asc);
            lo = last + 1;
        }
    }
}

fn compare_pivot_values(a: &Value, b: &Value) -> i32 {
    let ty = |x: &Value| -> i32 {
        match x {
            Value::Number(_) => 1,
            Value::Text(_) => 2,
            Value::Bool(_) => 4,
            Value::Error(_) => 0x10,
            _ => 0x100,
        }
    };
    match (a, b) {
        (Value::Number(x), Value::Number(y)) => {
            let d = (x - y).to_bits();
            let top = d & 0xffff_0000_0000_0000;
            if top == 0 || d & 0x7ff0_0000_0000_0000 == 0x7ff0_0000_0000_0000 {
                0
            } else if d >> 63 == 0 {
                1
            } else {
                -1
            }
        }
        _ => (ty(a) - ty(b)).signum(),
    }
}

fn grid_lines<'l>(lines: &'l [Line], hidden: &'l [Line]) -> Vec<(Option<usize>, &'l Line)> {
    let mut out = Vec::new();
    let mut pending: Vec<(usize, &Line)> = Vec::new();
    for (i, l) in lines.iter().enumerate() {
        while pending.last().is_some_and(|p| l.depth <= p.1.depth) {
            let (pi, pl) = pending.pop().expect("pending line");
            out.push(((pi != usize::MAX).then_some(pi), pl));
        }
        if l.top && l.values {
            pending.push((i, l));
        } else if l.top && l.kind == xlcalc_model::workbook::pivot_data::AUTO_SUB {
            pending.push((usize::MAX, l));
        } else if l.values {
            out.push((Some(i), l));
        }
    }
    while let Some((pi, pl)) = pending.pop() {
        out.push(((pi != usize::MAX).then_some(pi), pl));
    }
    out.extend(hidden.iter().map(|l| (None, l)));
    out
}

fn sxli_of(l: &Line, ax: &[Ax]) -> show::Sxli {
    if l.kind == xlcalc_model::workbook::pivot_data::GRAND {
        return show::Sxli {
            items: vec![xlcalc_model::workbook::pivot_data::NO_ITEM],
            kind: l.kind,
            data: l.data.unwrap_or(0),
            level: 0,
        };
    }
    let mut items = ax
        .iter()
        .take(l.depth as usize)
        .map(|a| match a {
            xlcalc_model::workbook::pivot_data::Ax::Field(f) => l
                .keys
                .iter()
                .find(|k| k.0 == *f)
                .map_or(xlcalc_model::workbook::pivot_data::NO_ITEM, |k| k.1),
            xlcalc_model::workbook::pivot_data::Ax::Values => l
                .data
                .map_or(xlcalc_model::workbook::pivot_data::NO_ITEM, |d| d as u32),
        })
        .collect::<Vec<u32>>();

    if !l.top && (2..=12).contains(&l.kind) {
        items.push(xlcalc_model::workbook::pivot_data::NO_ITEM);
    }
    show::Sxli {
        items,
        kind: l.kind,
        data: l.data.unwrap_or(0),
        level: l.depth as usize,
    }
}

fn show_spec(cx: &Ctx, rax: &[Ax], cax: &[Ax], d: usize) -> show::Spec {
    let sh = &cx.t.data[d].show;
    let kind = if (2..=15).contains(&sh.kind) {
        sh.kind - 1
    } else {
        0
    };
    let bf = sh.base_field.unwrap_or(DEFAULT_BASE);
    let (mut axis, dim) = match (
        rax.iter()
            .position(|a| *a == xlcalc_model::workbook::pivot_data::Ax::Field(bf)),
        cax.iter()
            .position(|a| *a == xlcalc_model::workbook::pivot_data::Ax::Field(bf)),
    ) {
        (Some(p), _) => (1, p),
        (_, Some(p)) => (2, p),
        _ => (0, 0),
    };
    let base = match sh.base_item {
        Some(BASE_PREVIOUS) => show::BaseItem::Prev,
        Some(BASE_NEXT) => show::BaseItem::Next,
        Some(i) => show::BaseItem::Item(i),

        None => show::BaseItem::Item(
            (0..cx.c.records.len())
                .map(|r| cx.c.idx[r][bf])
                .min()
                .unwrap_or(0),
        ),
    };

    if let show::BaseItem::Item(i) = base {
        if matches!(kind, 1..=3) && axis != 0 && cx.t.fields[bf].hidden.contains(&(i as usize)) {
            axis = 0;
        }
    }
    show::Spec {
        kind,
        axis,
        dim,
        base,
    }
}

pub fn render(t: &PivotTable, c: &PivotCache) -> Rendered {
    let grouped;
    let c = if t.fields.iter().any(|f| f.group.is_some()) {
        grouped = c.grouped(t);
        &grouped
    } else {
        c
    };
    let (rax, cax) = t.axes();
    let cx = Ctx::of(t, c);
    let nd = t.data.len();
    let empty = rax.is_empty() && cax.is_empty() && nd == 0;
    let mut out = xlcalc_model::workbook::pivot_data::Rendered::default();
    let npages = t.pages.len() as u32;

    let (page_rows, page_cols) = t.page_grid();
    let top = if npages > 0 { page_rows + 1 } else { 0 };
    out.top = top;
    if empty {
        out.rows = top + 18;
        out.cols = 3;
        out.table1 = Some(Rect::new(top, 0, top + 17, 2));
        out.data_body = Some(Rect::new(top + 1, 0, top + 17, 2));
        return out;
    }
    let mut rlines = cx.lines(&rax, true);
    let mut clines = cx.lines(&cax, false);

    if rax.is_empty() && nd == 0 {
        rlines.clear();
    }

    let row_vals = rax.contains(&xlcalc_model::workbook::pivot_data::Ax::Values);
    let col_vals = cax.contains(&xlcalc_model::workbook::pivot_data::Ax::Values);
    let grand_lines = |n: usize, vals: bool| -> Vec<Line> {
        let line = |data: Option<usize>, text: String| {
            let mut labels = vec![None; n];
            labels[0] = Some(Value::text(text));
            Line {
                labels,
                keys: vec![],
                data,
                values: true,
                func: None,
                depth: 0,
                kind: xlcalc_model::workbook::pivot_data::GRAND,
                top: false,
            }
        };
        if vals {
            (0..nd)
                .map(|d| line(Some(d), format!("Total {}", t.data[d].caption)))
                .collect()
        } else {
            vec![line(None, "Grand Total".into())]
        }
    };

    let mut hidden_rgrand = Vec::new();
    let mut hidden_cgrand = Vec::new();
    if t.col_grand && (!rax.is_empty() || nd > 0) && (row_vals || !rax.is_empty()) {
        rlines.extend(grand_lines(rax.len(), row_vals));
    } else if rax
        .iter()
        .any(|a| matches!(a, xlcalc_model::workbook::pivot_data::Ax::Field(_)))
    {
        hidden_rgrand = grand_lines(rax.len(), row_vals);
    }
    let real_col_field = cax
        .iter()
        .any(|a| matches!(a, xlcalc_model::workbook::pivot_data::Ax::Field(_)));
    if t.row_grand && real_col_field {
        clines.extend(grand_lines(cax.len(), col_vals));
    } else if real_col_field {
        hidden_cgrand = grand_lines(cax.len(), col_vals);
    }

    let virtual_col = cax.is_empty() && nd > 0;
    let ncl = cax.len();
    let real_cols = cax
        .iter()
        .any(|a| matches!(a, xlcalc_model::workbook::pivot_data::Ax::Field(_)));
    let hdr_rows: u32 = if real_cols {
        1 + ncl as u32
    } else {
        ncl.max(1) as u32
    };
    let compact = t.form == xlcalc_model::workbook::pivot_data::Form::Compact;
    let (row_col, row_ind) = t.row_columns(&rax);
    let per_field = rax
        .iter()
        .any(|a| matches!(a, xlcalc_model::workbook::pivot_data::Ax::Field(f) if t.fields[*f].form.is_some()));

    let caption_col = rax.is_empty() && real_cols && nd == 1;
    let left_cols: u32 = if rax.is_empty() {
        u32::from(caption_col)
    } else {
        row_col.last().map_or(0, |c| c + 1)
    };
    let ncols_data: u32 = if virtual_col {
        1
    } else if cax.is_empty() {
        0
    } else {
        clines.len() as u32
    };
    let width = left_cols + ncols_data;
    let height = hdr_rows + rlines.len() as u32;
    let mut cells: Vec<RCell> = Vec::new();
    let mut indents: Vec<(u32, u8)> = Vec::new();
    let mut value_keys: Vec<ValueKey> = Vec::new();
    let mut label_cells: Vec<(u32, u32, usize, Option<u32>)> = Vec::new();
    let mut hdr_cells: Vec<(u32, u32, u8)> = Vec::new();
    let mut fit: Vec<PivotFit> = Vec::new();
    let mut put = |r: u32, col: u32, v: Value| {
        cells.push(RCell {
            row: top + r,
            col,
            value: v,
        });
    };
    let txt = |s: &str| Value::Text(s.into());

    let last_hdr = hdr_rows - 1;
    if left_cols > 0 && !caption_col {
        if per_field {
            for j in 0..left_cols {
                let compact_col = compact
                    || rax
                        .iter()
                        .any(|a| matches!(a, xlcalc_model::workbook::pivot_data::Ax::Field(f) if t.eff_form(*f) == xlcalc_model::workbook::pivot_data::Form::Compact));
                let name = if j == 0 && (compact_col || t.row_caption.is_some()) {
                    t.row_caption.as_deref().unwrap_or("Row Labels").to_string()
                } else {
                    match rax.get(row_col.iter().position(|c| *c == j).unwrap_or(0)) {
                        Some(xlcalc_model::workbook::pivot_data::Ax::Field(f)) => {
                            t.field_name(c, *f).to_string()
                        }
                        _ => "Values".to_string(),
                    }
                };
                put(last_hdr, j, txt(&name));
                if j == 0 {
                    hdr_cells.push((top + last_hdr, 0, 2));
                }
                fit.push(PivotFit::header(top + last_hdr, j, BUTTON_PX));
            }
        } else if compact {
            put(
                last_hdr,
                0,
                txt(t.row_caption.as_deref().unwrap_or("Row Labels")),
            );
            hdr_cells.push((top + last_hdr, 0, 2));
            fit.push(PivotFit::header(top + last_hdr, 0, BUTTON_PX));
        } else {
            for (i, a) in rax.iter().enumerate() {
                let name = match a {
                    xlcalc_model::workbook::pivot_data::Ax::Field(f) => {
                        t.field_name(c, *f).to_string()
                    }
                    xlcalc_model::workbook::pivot_data::Ax::Values => "Values".to_string(),
                };
                put(last_hdr, i as u32, txt(&name));
                fit.push(PivotFit::header(top + last_hdr, i as u32, BUTTON_PX));
            }
        }
    }
    if virtual_col && rax.contains(&xlcalc_model::workbook::pivot_data::Ax::Values) {
    } else if virtual_col {
        put(last_hdr, left_cols, txt(&t.data[0].caption));
        hdr_cells.push((top + last_hdr, left_cols, 1));
        fit.push(PivotFit::header(top + last_hdr, left_cols, 0));
    } else {
        if real_cols {
            if nd == 1 && !caption_col {
                put(0, 0, txt(&t.data[0].caption));
                hdr_cells.push((top, 0, 1));
                fit.push(PivotFit::header(top, 0, 0));
            }
            if compact {
                put(
                    0,
                    left_cols,
                    txt(t.col_caption.as_deref().unwrap_or("Column Labels")),
                );
                hdr_cells.push((top, left_cols, 3));
                fit.push(PivotFit::header(top, left_cols, BUTTON_PX));
            } else {
                for (k, a) in cax.iter().enumerate() {
                    let name = match a {
                        xlcalc_model::workbook::pivot_data::Ax::Field(f) => {
                            t.field_name(c, *f).to_string()
                        }
                        xlcalc_model::workbook::pivot_data::Ax::Values => "Values".to_string(),
                    };
                    put(0, left_cols + k as u32, txt(&name));
                    fit.push(PivotFit::header(top, left_cols + k as u32, BUTTON_PX));
                }
            }
        }
        let base = u32::from(real_cols);
        for (j, l) in clines.iter().enumerate() {
            for (lv, lab) in l.labels.iter().enumerate() {
                if let Some(s) = lab {
                    if let Some(xlcalc_model::workbook::pivot_data::Ax::Field(f)) = cax.get(lv) {
                        let item = l.keys.iter().find(|k| k.0 == *f).map(|k| k.1);
                        label_cells.push((top + base + lv as u32, left_cols + j as u32, *f, item));
                    }
                    let parent = lv + 1 < cax.len() && !l.keys.is_empty();
                    fit.push(PivotFit::header(
                        top + base + lv as u32,
                        left_cols + j as u32,
                        if parent { PARENT_PX } else { 0 },
                    ));
                    put(base + lv as u32, left_cols + j as u32, s.clone());
                }
            }
        }
    }

    if caption_col {
        put(hdr_rows, 0, txt(&t.data[0].caption));
        hdr_cells.push((top + hdr_rows, 0, 1));
        fit.push(PivotFit::header(top + hdr_rows, 0, 0));
    }
    for (i, l) in rlines.iter().enumerate() {
        let r = hdr_rows + i as u32;
        for (lv, lab) in l.labels.iter().enumerate() {
            if let Some(s) = lab {
                let col = row_col[lv];
                let level = row_ind[lv];
                if compact || (per_field && (level > 0 || row_col.get(lv + 1) == Some(&col))) {
                    indents.push((top + r, (level as i32 * t.opts.compact_indent) as u8));
                }

                let mut grand = true;
                let mut total = true;
                if rax.get(lv) == Some(&xlcalc_model::workbook::pivot_data::Ax::Values) {
                    let is_total = matches!(s, Value::Text(x)
                        if t.data.iter().any(|d| format!("Total {}", d.caption) == **x));
                    grand = is_total;
                    total = is_total;
                }
                if let Some(xlcalc_model::workbook::pivot_data::Ax::Field(f)) = rax.get(lv) {
                    let item = l.keys.iter().find(|k| k.0 == *f).map(|k| k.1);
                    label_cells.push((top + r, col, *f, item));
                    grand = item.is_none();
                    total = match (item, s) {
                        (Some(i), Value::Text(x)) => c.fields[*f]
                            .items
                            .get(i as usize)
                            .is_none_or(|it| it.label != **x),
                        (Some(_), _) => false,
                        (None, _) => true,
                    };
                }
                let parent = !total && lv + 1 < rax.len();
                let indent = if level > 0 && !total {
                    compact_indent_px(level, t.opts.compact_indent)
                } else {
                    0
                };
                fit.push(PivotFit {
                    row: top + r,
                    col,
                    bold: grand || parent,
                    extra: indent
                        + if parent || (level > 0 && !total) {
                            PARENT_PX
                        } else {
                            0
                        },
                });
                put(r, col, s.clone());
            }
        }
    }

    if nd > 0 && !rlines.is_empty() && !clines.is_empty() {
        let grows = grid_lines(&rlines, &hidden_rgrand);
        let gcols = grid_lines(&clines, &hidden_cgrand);
        let raw: Vec<Vec<Value>> = grows
            .iter()
            .map(|(_, rl)| {
                gcols
                    .iter()
                    .map(|(_, cl)| {
                        let d = rl.data.or(cl.data).or((nd == 1).then_some(0));
                        let Some(d) = d else { return Value::Blank };
                        let mut keys = rl.keys.clone();
                        keys.extend(cl.keys.iter().copied());
                        match rl.func.or(cl.func) {
                            Some(fo) => cx.agg_func(fo, d, &keys),
                            None => cx.agg(d, &keys),
                        }
                    })
                    .collect()
            })
            .collect();
        let sxli = |ls: &[(Option<usize>, &Line)], ax: &[Ax]| -> Vec<show::Sxli> {
            ls.iter().map(|(_, l)| sxli_of(l, ax)).collect()
        };
        let mut grid = show::Grid {
            rows: sxli(&grows, &rax),
            cols: sxli(&gcols, &cax),
            row_values: rax
                .iter()
                .map(|a| *a == xlcalc_model::workbook::pivot_data::Ax::Values)
                .collect(),
            col_values: cax
                .iter()
                .map(|a| *a == xlcalc_model::workbook::pivot_data::Ax::Values)
                .collect(),
            cells: raw
                .iter()
                .map(|r| r.iter().map(show::XNum::from_value).collect())
                .collect(),
            nd,
            data_axis: if row_vals {
                1
            } else if col_vals {
                2
            } else {
                0
            },
        };
        let sel = |ls: &[(Option<usize>, &Line)], ax: &[Ax], base: u32| -> Vec<SelLine> {
            let mut shown: Vec<(usize, &Line)> =
                ls.iter().filter_map(|(i, l)| Some(((*i)?, *l))).collect();
            shown.sort_by_key(|x| x.0);
            let mut prev: Vec<u32> = Vec::new();
            shown
                .into_iter()
                .map(|(i, l)| {
                    let s = sxli_of(l, ax);
                    let shared = s.items.iter().zip(&prev).take_while(|(a, b)| a == b);
                    let same = shared.count().min(s.level.saturating_sub(1));
                    if s.level > 0 {
                        prev.clone_from(&s.items);
                    }
                    SelLine {
                        at: base + i as u32,
                        items: s.items,
                        level: s.level,
                        same,

                        kind: match (l.values, l.top) {
                            (false, _) => xlcalc_model::workbook::pivot_data::NON_VALUE,
                            (true, true) => xlcalc_model::workbook::pivot_data::DATA,
                            (true, false) => s.kind,
                        },
                        data: l.data,
                    }
                })
                .collect()
        };
        out.sel_rows = sel(&grows, &rax, top + hdr_rows);
        out.sel_cols = sel(&gcols, &cax, left_cols);
        let specs: Vec<show::Spec> = (0..nd).map(|d| show_spec(&cx, &rax, &cax, d)).collect();
        for (d, spec) in specs.iter().enumerate() {
            grid.apply(d, spec);
        }
        for (gi, (ri, rl)) in grows.iter().enumerate() {
            let Some(i) = *ri else { continue };
            for (gj, (cj, cl)) in gcols.iter().enumerate() {
                let Some(j) = *cj else { continue };
                let d = rl.data.or(cl.data).or((nd == 1).then_some(0));
                let Some(d) = d else { continue };
                let k = specs[d].kind;
                let mut v = grid.cells[gi][gj].to_value();

                let shown = k > 0
                    && match raw[gi][gj] {
                        Value::Number(_) => true,
                        Value::Blank => !matches!(k, 2 | 3 | 0xd | 0xe),
                        _ => false,
                    };
                if matches!(v, Value::Blank) {
                    v = if t.opts.display_null {
                        option_string_value(&t.opts.null_string)
                    } else {
                        Value::Error(xlcalc_core::XlError::DIV0)
                    };
                }
                if matches!(v, Value::Error(_)) && t.opts.display_error {
                    v = option_string_value(&t.opts.error_string);
                }
                if shown || !matches!(v, Value::Blank) {
                    let mut keys = rl.keys.clone();
                    keys.extend(cl.keys.iter().copied());
                    value_keys.push(ValueKey {
                        row: top + hdr_rows + i as u32,
                        col: left_cols + j as u32,
                        keys,
                        data: d,
                    });
                    if !matches!(v, Value::Blank) {
                        put(hdr_rows + i as u32, left_cols + j as u32, v);
                    }
                }
            }
        }
    }

    for (k, f) in t.pages.iter().enumerate() {
        let k = k as u32;
        let (row, col) = if t.page_over {
            (k / page_cols, k % page_cols)
        } else {
            (k % page_rows, k / page_rows)
        };
        cells.push(RCell {
            row,
            col: col * 3,
            value: txt(&c.fields[*f].name),
        });
        cells.push(RCell {
            row,
            col: col * 3 + 1,
            value: txt(&page_text(t, c, *f)),
        });
    }
    let page_width = (3 * page_cols).saturating_sub(1);
    if npages > 0 {
        out.page = Some(Rect::new(0, 0, page_rows - 1, page_width - 1));
    }
    out.cells = cells;
    out.indents = indents;
    out.value_keys = value_keys;
    out.label_cells = label_cells;
    out.hdr_cells = hdr_cells;
    out.fit = fit;

    let mut col_levels = vec![2u8; left_cols as usize];
    if virtual_col {
        col_levels.push(1);
    } else {
        col_levels.extend(
            clines
                .iter()
                .map(|l| if real_cols { l.depth + 1 } else { 1 }),
        );
    }
    out.col_levels = col_levels;
    out.compact = compact;
    out.hdr_rows = hdr_rows;
    out.left_cols = left_cols;
    out.real_cols = real_cols;
    out.row_items = axis_items(t, c, &rax, &rlines, true);
    out.col_items = axis_items(t, c, &cax, &clines, false);
    out.rows = top + height;
    out.cols = width.max(page_width);
    out.table1 = Some(Rect::new(top, 0, top + height - 1, width.saturating_sub(1)));

    if left_cols > 0 && !caption_col {
        out.row = Some(Rect::new(
            top + last_hdr,
            0,
            top + height - 1,
            left_cols - 1,
        ));
    }
    if real_cols || col_vals {
        out.column = Some(Rect::new(top, left_cols, top + last_hdr, width - 1));
    }
    if ncols_data > 0 && !rlines.is_empty() {
        out.data_body = Some(Rect::new(
            top + hdr_rows,
            left_cols,
            top + height - 1,
            width - 1,
        ));
    }
    if nd == 0 && height > 1 {
        out.data_body = Some(Rect::new(
            top + 1,
            0,
            top + height - 1,
            width.saturating_sub(1),
        ));
    }
    out.data_label = if nd == 1 && real_cols {
        Some(Rect::new(top, 0, top, 0))
    } else if nd > 1 && col_vals {
        let vpos = cax
            .iter()
            .position(|a| *a == xlcalc_model::workbook::pivot_data::Ax::Values)
            .unwrap_or(0) as u32;
        let row = top + u32::from(real_cols) + vpos;
        Some(Rect::new(row, left_cols, row, width - 1))
    } else if nd > 1 && row_vals {
        let vpos = rax
            .iter()
            .position(|a| *a == xlcalc_model::workbook::pivot_data::Ax::Values)
            .unwrap_or(0) as u32;
        match (compact, out.row) {
            (false, Some(r)) => Some(Rect::new(r.r0, vpos, r.r1, vpos)),
            (_, r) => r,
        }
    } else {
        None
    };
    out
}

fn pass_hidden(c: &PivotCache, hidden: &[Vec<usize>]) -> Vec<usize> {
    (0..c.records.len())
        .filter(|&r| {
            hidden
                .iter()
                .enumerate()
                .all(|(f, h)| h.is_empty() || !h.contains(&(c.idx[r][f] as usize)))
        })
        .collect()
}

pub fn page_text(t: &PivotTable, c: &PivotCache, f: usize) -> String {
    let pf = &t.fields[f];
    if let Some(i) = pf.page_item {
        return c.fields[f].items[i as usize].label.clone();
    }
    if !pf.hidden.is_empty() {
        let n = c.fields[f].items.len();
        let vis: Vec<usize> = (0..n).filter(|i| !pf.hidden.contains(i)).collect();
        if pf.multi_page && vis.len() == 1 {
            return c.fields[f].items[vis[0]].label.clone();
        }
        return "(Multiple Items)".to_string();
    }
    "(All)".to_string()
}
fn label_matches(kind: i32, label: &str, v1: &str, v2: &str) -> bool {
    let (l, a, b) = (label.to_lowercase(), v1.to_lowercase(), v2.to_lowercase());
    match kind {
        15 => l == a,
        16 => l != a,
        17 => l.starts_with(&a),
        18 => !l.starts_with(&a),
        19 => l.ends_with(&a),
        20 => !l.ends_with(&a),
        21 => l.contains(&a),
        22 => !l.contains(&a),
        23 => l > a,
        24 => l >= a,
        25 => l < a,
        26 => l <= a,
        27 => l >= a && l <= b,
        28 => !(l >= a && l <= b),
        _ => true,
    }
}

#[derive(Clone, Debug, Default)]
pub struct Hide {
    pub hard: Vec<Vec<usize>>,

    pub all: Vec<Vec<usize>>,

    pub parent: Vec<ParentHide>,
}

#[derive(Clone, Debug)]
pub struct ParentHide {
    pub field: usize,
    pub keys: Vec<(usize, u32)>,
    pub items: Vec<usize>,
}
impl Hide {
    fn hides_record(&self, c: &PivotCache, r: usize) -> bool {
        self.hides_items(&c.idx[r])
    }

    fn hides_items(&self, idx: &[u32]) -> bool {
        self.parent.iter().any(|p| {
            p.items.contains(&(idx[p.field] as usize)) && p.keys.iter().all(|&(f, i)| idx[f] == i)
        })
    }

    fn hidden_under(&self, field: usize, item: usize, keys: &[(usize, u32)]) -> bool {
        self.all[field].contains(&item)
            || self.parent.iter().any(|p| {
                p.field == field
                    && p.items.contains(&item)
                    && p.keys.iter().all(|k| keys.contains(k))
            })
    }
}

fn value_keep(
    kind: i32,
    a: f64,
    b: f64,
    vals: &[(usize, Option<f64>)],
    errs: &[usize],
) -> Vec<usize> {
    match kind {
        7..=14 => vals
            .iter()
            .filter(|(_, v)| {
                v.is_some_and(|x| match kind {
                    7 => x == a,
                    8 => x != a,
                    9 => x > a,
                    10 => x >= a,
                    11 => x < a,
                    12 => x <= a,
                    13 => x >= a && x <= b,
                    _ => !(x >= a && x <= b),
                })
            })
            .map(|(i, _)| *i)
            .collect(),
        1..=6 => {
            let desc = matches!(kind, 1 | 3 | 5);
            let mut order: Vec<(usize, f64)> = vals
                .iter()
                .filter_map(|(i, v)| v.map(|x| (*i, x)))
                .collect();
            order.sort_by(|x, y| {
                let o = x.1.total_cmp(&y.1);
                if desc {
                    o.reverse()
                } else {
                    o
                }
            });
            let total: f64 = order.iter().map(|x| x.1).sum();

            order.extend(errs.iter().map(|&i| (i, 0.0)));
            let mut keep = Vec::new();
            let mut cum = 0.0;
            let mut last: Option<f64> = None;
            for (i, x) in order {
                match kind {
                    1 | 2 => {
                        if (keep.len() as f64) >= a && last != Some(x) {
                            break;
                        }
                    }
                    3 | 4 => {
                        if total != 0.0 && cum / total * 100.0 >= a {
                            break;
                        }
                    }
                    _ => {
                        if cum >= a {
                            break;
                        }
                    }
                }
                cum += x;
                last = Some(x);
                keep.push(i);
            }
            keep
        }
        _ => vals.iter().map(|(i, _)| *i).collect(),
    }
}

pub fn effective_hidden(t: &PivotTable, c: &PivotCache) -> Hide {
    let mut hidden: Vec<Vec<usize>> = t.fields.iter().map(|f| f.hidden.clone()).collect();

    for (f, h) in hidden.iter_mut().enumerate() {
        let on = t
            .rows
            .contains(&xlcalc_model::workbook::pivot_data::Ax::Field(f))
            || t.cols
                .contains(&xlcalc_model::workbook::pivot_data::Ax::Field(f))
            || t.pages.contains(&f);
        if !on {
            h.clear();
        }
    }
    for (f, pf) in t.fields.iter().enumerate() {
        if let (Some(sel), true) = (pf.page_item, t.pages.contains(&f)) {
            hidden[f] = (0..c.fields[f].items.len())
                .filter(|&i| i != sel as usize)
                .collect();
        }
    }
    for (f, pf) in t.fields.iter().enumerate() {
        let Some(flt) = &pf.filter else { continue };
        if !(15..=28).contains(&flt.kind) {
            continue;
        }
        let text = |v: &Value| match v {
            Value::Text(s) => s.to_string(),
            Value::Number(x) => xlcalc_core::number::format_general(*x),
            _ => String::new(),
        };
        let (v1, v2) = (text(&flt.v1), text(&flt.v2));
        for (i, item) in c.fields[f].items.iter().enumerate() {
            if !label_matches(flt.kind, &item.label, &v1, &v2) && !hidden[f].contains(&i) {
                hidden[f].push(i);
            }
        }
    }
    let mut hide = Hide {
        hard: hidden.clone(),
        all: hidden,
        parent: Vec::new(),
    };

    let (rax, cax) = t.axes();
    let mut order: Vec<usize> = Vec::new();
    let mut parents: Vec<Vec<usize>> = vec![Vec::new(); t.fields.len()];
    for ax in [&rax, &cax] {
        let mut before: Vec<usize> = Vec::new();
        for a in ax {
            if let xlcalc_model::workbook::pivot_data::Ax::Field(f) = a {
                parents[*f] = before.clone();
                before.push(*f);
                order.push(*f);
            }
        }
    }
    let rest: Vec<usize> = (0..t.fields.len()).filter(|f| !order.contains(f)).collect();
    order.extend(rest);
    for f in order {
        let Some(flt) = &t.fields[f].filter else {
            continue;
        };
        let Some(d) = flt.data.filter(|_| !(15..=28).contains(&flt.kind)) else {
            continue;
        };

        if !t
            .rows
            .contains(&xlcalc_model::workbook::pivot_data::Ax::Field(f))
            && !t
                .cols
                .contains(&xlcalc_model::workbook::pivot_data::Ax::Field(f))
            && !t.pages.contains(&f)
        {
            continue;
        }
        let n = c.fields[f].items.len();
        let base: Vec<usize> = pass_hidden(c, &hide.all)
            .into_iter()
            .filter(|&r| !hide.hides_record(c, r))
            .collect();
        let probe = Ctx::new(t, c, hide.clone(), base.clone(), base.clone());
        let num = |v: &Value| match v {
            Value::Number(x) => *x,
            _ => f64::NAN,
        };
        let (a, b) = (num(&flt.v1), num(&flt.v2));
        let eval = |keys: &[(usize, u32)], items: Vec<usize>| {
            let mut vals: Vec<(usize, Option<f64>)> = Vec::new();
            let mut errs: Vec<usize> = Vec::new();
            for i in items {
                let mut ks = keys.to_vec();
                ks.push((f, i as u32));
                match probe.agg(d, &ks) {
                    Value::Number(x) => vals.push((i, Some(x))),
                    Value::Error(_) => {
                        vals.push((i, None));
                        errs.push(i);
                    }
                    _ => vals.push((i, None)),
                }
            }
            value_keep(flt.kind, a, b, &vals, &errs)
        };
        if parents[f].is_empty() {
            let items: Vec<usize> = (0..n).filter(|i| !hide.all[f].contains(i)).collect();
            let keep = eval(&[], items);
            for i in 0..n {
                if !keep.contains(&i) && !hide.all[f].contains(&i) {
                    hide.all[f].push(i);
                }
            }
            continue;
        }

        let mut combos: Vec<Vec<(usize, u32)>> = Vec::new();
        for &r in &base {
            let k: Vec<(usize, u32)> = parents[f].iter().map(|&p| (p, c.idx[r][p])).collect();
            if !combos.contains(&k) {
                combos.push(k);
            }
        }
        for k in combos {
            let mut items: Vec<usize> = Vec::new();
            for &r in &base {
                if k.iter().all(|&(p, i)| c.idx[r][p] == i) {
                    let it = c.idx[r][f] as usize;
                    if !items.contains(&it) && !hide.all[f].contains(&it) {
                        items.push(it);
                    }
                }
            }
            items.sort_unstable();
            let keep = eval(&k, items.clone());
            let gone: Vec<usize> = items.into_iter().filter(|i| !keep.contains(i)).collect();
            if !gone.is_empty() {
                hide.parent.push(ParentHide {
                    field: f,
                    keys: k,
                    items: gone,
                });
            }
        }
    }
    hide
}

pub fn shown_order(t: &PivotTable, c: &PivotCache, f: usize) -> Vec<u32> {
    let cx = Ctx::of(t, c);
    let mut v = cx.children(f, &[]);
    let n = c.fields[f].items.len() as u32;
    v.retain(|&i| i < n);
    let rest: Vec<u32> = (0..n).filter(|i| !v.contains(i)).collect();
    v.extend(rest);
    v
}
fn axis_items(
    t: &PivotTable,
    c: &PivotCache,
    ax: &[Ax],
    lines: &[Line],
    is_row: bool,
) -> Vec<AxItem> {
    let tabular = t.form == xlcalc_model::workbook::pivot_data::Form::Tabular;
    let mut out: Vec<AxItem> = Vec::new();
    let mut prev: Vec<u32> = Vec::new();
    for l in lines {
        let values_only = matches!(ax, [xlcalc_model::workbook::pivot_data::Ax::Values]);
        if l.keys.is_empty() && l.labels.iter().flatten().count() > 0 && !values_only {
            let d = l.data;
            out.push(AxItem {
                kind: 2,
                r: 0,
                xs: vec![d.unwrap_or(0) as u32],
                i: d.filter(|&d| d > 0).map(|d| d as u32),
            });
            continue;
        }
        let Some(depth) = l.labels.iter().rposition(|x| x.is_some()).map(|p| p + 1) else {
            continue;
        };
        let mut path: Vec<u32> = Vec::new();
        let mut has_values = false;
        for a in ax.iter().take(depth) {
            match a {
                xlcalc_model::workbook::pivot_data::Ax::Field(f) => {
                    let item = l.keys.iter().find(|k| k.0 == *f).map_or(0, |k| k.1);
                    let order = display_order(t, c, *f);
                    path.push(order.iter().position(|&o| o == item).unwrap_or(0) as u32);
                }
                xlcalc_model::workbook::pivot_data::Ax::Values => {
                    has_values = true;
                    path.push(l.data.unwrap_or(0) as u32);
                }
            }
        }
        let default = (!is_row || tabular) && depth < ax.len() && !has_values;
        let r = if default {
            0
        } else {
            path.iter().zip(&prev).take_while(|(a, b)| a == b).count() as u32
        };
        let r = r.min(path.len().saturating_sub(1) as u32);
        let custom = l
            .func
            .and_then(|f| (2..=12u8).find(|&ix| sub_func(ix).0 == f));
        out.push(AxItem {
            kind: custom.map_or(u8::from(default), |ix| 10 + ix),
            r,
            xs: path[r as usize..].to_vec(),
            i: l.data.filter(|&d| d > 0 && has_values).map(|d| d as u32),
        });
        prev = path;
    }
    out
}

#[derive(Clone, Debug)]
pub enum CellRole {
    Label(usize, usize, Option<u32>),

    Header(usize, u8),
}

pub fn item_formula_names(formula: &str, mut f: impl FnMut(&str)) -> bool {
    let mut seen = true;
    let text = subst_idents(formula, |name| {
        f(name);
        Some(1.0)
    });
    if let Some(text) = text {
        let wb = ScratchBook::new();
        let at = CellAddr::new(wb.model.active_sheet(), 0, 0);
        seen = wb
            .model
            .compile_normalized(&text, at, xlcalc_model::workbook::CompileEnv::default())
            .is_ok();
    }
    seen && text_is_some(formula)
}
fn text_is_some(formula: &str) -> bool {
    subst_idents(formula, |_| Some(1.0)).is_some()
}

pub fn pivot_place(model: &mut Model, ti: usize) {
    let Some(t) = model.doc().pivots.tables.get(ti) else {
        return;
    };
    let Some(c) = model.doc().pivots.caches.get(t.cache) else {
        return;
    };
    let r = render(t, c);
    let lay = &model.pivot_layouts[ti];
    let origin = lay.row0.saturating_sub(r.top);
    let col0 = lay.col0;
    let abs = |x: Rect| Rect::new(origin + x.r0, col0 + x.c0, origin + x.r1, col0 + x.c1);
    let ranges = Ranges {
        table1: r.table1.map(abs),
        table2: Some(abs(Rect::new(
            0,
            0,
            r.rows.saturating_sub(1),
            r.cols.saturating_sub(1),
        ))),
        row: r.row.map(abs),
        column: r.column.map(abs),
        data_body: r.data_body.map(abs),
        data_label: r.data_label.map(abs),
        page: r.page.map(abs),
    };
    let mut place = model.pivot_layouts[ti].clone();
    place.written = ranges.table2;
    place.layout = Some(r);
    model.doc_mut().pivots.tables[ti].ranges = ranges;
    model.pivot_set_layout(ti, place);
}
pub fn pivot_cell_role(model: &Model, addr: CellAddr) -> Option<CellRole> {
    let at = Rect::cell(addr.row, addr.col);
    let ti = model.pivot_meeting(addr.sheet, &at)?;
    let t = &model.doc().pivots.tables[ti];
    let lay = &model.pivot_layouts[ti];
    let c = model.doc().pivots.caches.get(t.cache)?;
    let c = &c.grouped(t);
    let r = render(t, c);
    let origin = lay.row0.checked_sub(r.top)?;
    let hit = |row: u32, col: u32| origin + row == addr.row && lay.col0 + col == addr.col;
    if let Some(l) = r.label_cells.iter().find(|l| hit(l.0, l.1)) {
        return Some(CellRole::Label(ti, l.2, l.3));
    }
    r.hdr_cells
        .iter()
        .find(|h| hit(h.0, h.1))
        .map(|h| CellRole::Header(ti, h.2))
}

pub fn pivot_sort_order(
    model: &Model,
    addr: CellAddr,
    desc: bool,
) -> Option<(usize, usize, Vec<u32>)> {
    let at = Rect::cell(addr.row, addr.col);
    let ti = model.pivot_meeting(addr.sheet, &at)?;
    let t = &model.doc().pivots.tables[ti];
    let lay = &model.pivot_layouts[ti];
    let c = model.doc().pivots.caches.get(t.cache)?;
    let r0 = render(t, c);
    let origin = lay.row0.checked_sub(r0.top)?;
    let mut t2 = t.clone();
    let field;
    if let Some(l) = r0
        .label_cells
        .iter()
        .find(|l| origin + l.0 == addr.row && lay.col0 + l.1 == addr.col)
    {
        field = l.2;
        t2.fields[field].sort = xlcalc_model::workbook::pivot_data::Sort::Name(desc);
    } else {
        let vk = r0
            .value_keys
            .iter()
            .find(|v| origin + v.row == addr.row && lay.col0 + v.col == addr.col)?;
        field = t
            .rows
            .iter()
            .rev()
            .filter_map(|a| match a {
                xlcalc_model::workbook::pivot_data::Ax::Field(f) => Some(*f),
                _ => None,
            })
            .find(|f| vk.keys.iter().any(|k| k.0 == *f))?;
        t2.fields[field].sort = xlcalc_model::workbook::pivot_data::Sort::Data(desc, vk.data);
    }
    let r = render(&t2, c);
    let mut order: Vec<u32> = Vec::new();
    for l in &r.label_cells {
        if l.2 == field {
            if let Some(i) = l.3 {
                if !order.contains(&i) {
                    order.push(i);
                }
            }
        }
    }
    let n = c.fields[field].items.len() as u32;
    for i in 0..n {
        if !order.contains(&i) {
            order.push(i);
        }
    }
    Some((ti, field, order))
}

pub fn pivot_label_at(model: &Model, addr: CellAddr) -> Option<(usize, usize, Option<u32>)> {
    let at = Rect::cell(addr.row, addr.col);
    let ti = model.pivot_meeting(addr.sheet, &at)?;
    let t = &model.doc().pivots.tables[ti];
    let lay = &model.pivot_layouts[ti];
    let c = model.doc().pivots.caches.get(t.cache)?;
    let r = render(t, c);
    let origin = lay.row0.checked_sub(r.top)?;
    r.label_cells
        .iter()
        .find(|l| origin + l.0 == addr.row && lay.col0 + l.1 == addr.col)
        .map(|l| (ti, l.2, l.3))
}

pub fn pivot_chart_series(model: &Model, ti: usize) -> usize {
    let t = &model.doc().pivots.tables[ti];
    let Some(c) = model.doc().pivots.caches.get(t.cache) else {
        return 0;
    };
    let r = render(t, c);
    let need: Vec<usize> = t
        .cols
        .iter()
        .filter_map(|a| match a {
            xlcalc_model::workbook::pivot_data::Ax::Field(f) => Some(*f),
            _ => None,
        })
        .collect();
    let mut cols: Vec<u32> = r
        .value_keys
        .iter()
        .filter(|v| need.iter().all(|f| v.keys.iter().any(|k| k.0 == *f)))
        .map(|v| v.col)
        .collect();
    cols.sort_unstable();
    cols.dedup();
    cols.len()
}

pub fn pivot_label_above(model: &Model, addr: CellAddr) -> Option<(usize, usize, Option<u32>)> {
    let at = Rect::cell(addr.row, addr.col);
    let ti = model.pivot_meeting(addr.sheet, &at)?;
    let t = &model.doc().pivots.tables[ti];
    let lay = &model.pivot_layouts[ti];
    let c = model.doc().pivots.caches.get(t.cache)?;
    let r = render(t, c);
    let origin = lay.row0.checked_sub(r.top)?;
    r.label_cells
        .iter()
        .filter(|l| lay.col0 + l.1 == addr.col && origin + l.0 < addr.row)
        .max_by_key(|l| l.0)
        .map(|l| (ti, l.2, l.3))
}

pub fn pivot_header_field(model: &Model, addr: CellAddr) -> Option<(usize, usize)> {
    let at = Rect::cell(addr.row, addr.col);
    let ti = model.pivot_meeting(addr.sheet, &at)?;
    let t = &model.doc().pivots.tables[ti];
    let lay = &model.pivot_layouts[ti];
    let c = model.doc().pivots.caches.get(t.cache)?;
    let r = render(t, c);
    let origin = lay.row0.checked_sub(r.top)?;
    let (hr, hc) = (
        addr.row.checked_sub(origin)?,
        addr.col.checked_sub(lay.col0)?,
    );
    if hr < r.top || hr >= r.top + r.hdr_rows {
        return None;
    }
    r.label_cells
        .iter()
        .filter(|l| l.1 == hc && l.0 > hr)
        .min_by_key(|l| l.0)
        .map(|l| (ti, l.2))
}

pub fn pivot_detail_at(model: &Model, addr: CellAddr) -> Option<Vec<Vec<Value>>> {
    let at = Rect::cell(addr.row, addr.col);
    let ti = model.pivot_meeting(addr.sheet, &at)?;
    let t = &model.doc().pivots.tables[ti];
    let lay = &model.pivot_layouts[ti];
    let c = model.doc().pivots.caches.get(t.cache)?;
    let r = render(t, c);
    let origin = lay.row0.checked_sub(r.top)?;
    let vk = r
        .value_keys
        .iter()
        .find(|v| origin + v.row == addr.row && lay.col0 + v.col == addr.col)?;
    let grouped;
    let c = if t.fields.iter().any(|f| f.group.is_some()) {
        grouped = c.grouped(t);
        &grouped
    } else {
        c
    };
    let cx = Ctx::of(t, c);
    let cols: Vec<usize> = (0..c.fields.len())
        .filter(|&f| c.fields[f].formula.is_none())
        .collect();
    let mut out = vec![cols
        .iter()
        .map(|&f| Value::from(c.fields[f].name.clone()))
        .collect::<Vec<_>>()];
    for rec in cx.detail_recs(&vk.keys) {
        out.push(cols.iter().map(|&f| c.records[rec][f].clone()).collect());
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::default_group_step;

    #[test]
    fn group_step_is_a_floored_power_of_ten_of_a_third_of_the_span() {
        assert_eq!(default_group_step(1.0, 9.0), 1.0);
        assert_eq!(default_group_step(1.0, 25.0), 1.0);
        assert_eq!(default_group_step(1.0, 31.0), 10.0);
        assert_eq!(default_group_step(1.0, 100.0), 10.0);
        assert_eq!(default_group_step(0.1, 0.5), 0.1);
        assert_eq!(default_group_step(5.0, 6.0), 0.1);
        assert_eq!(default_group_step(0.002, 0.02), 0.001);
        assert_eq!(default_group_step(3.0, 3.0), 1.0);
    }

    use xlcalc_model::workbook::pivot_query::{name_position, scan_name_terms};

    fn chars(s: &str) -> Vec<char> {
        s.chars().collect()
    }

    fn scanned(s: &str) -> Option<Vec<(String, u8, bool)>> {
        let cs = chars(s);
        scan_name_terms(&cs).map(|ts| {
            ts.iter()
                .map(|t| {
                    (
                        cs[t.start..t.start + t.len].iter().collect::<String>(),
                        t.class,
                        t.quoted,
                    )
                })
                .collect()
        })
    }

    fn w(t: &str, c: u8) -> (String, u8, bool) {
        (t.to_string(), c, false)
    }

    #[test]
    fn scanner_splits_words_and_brackets() {
        assert_eq!(scanned("East"), Some(vec![w("East", 1)]));
        assert_eq!(
            scanned("  Region   East  Sales "),
            Some(vec![w("Region", 1), w("East", 1), w("Sales", 1)])
        );

        assert_eq!(
            scanned("Region[East, West]"),
            Some(vec![w("Region", 1), w("East", 2), w("West", 2)])
        );
        assert_eq!(
            scanned("Region[East;Sum] Sales"),
            Some(vec![
                w("Region", 1),
                w("East", 2),
                w("Sum", 3),
                w("Sales", 1)
            ])
        );

        assert_eq!(scanned("a:b"), Some(vec![w("a", 1), w("b", 4)]));
        assert_eq!(
            scanned("F[a:b]"),
            Some(vec![w("F", 1), w("a", 2), w("b", 5)])
        );

        assert_eq!(scanned("F[ a b ]"), Some(vec![w("F", 1), w("a b", 2)]));
    }

    #[test]
    fn scanner_quotes() {
        assert_eq!(
            scanned("'North America' x"),
            Some(vec![("North America".into(), 1, true), w("x", 1)])
        );

        assert_eq!(scanned("'it''s'"), Some(vec![("it''s".into(), 1, true)]));

        assert_eq!(scanned("''"), Some(vec![(String::new(), 1, true)]));

        assert_eq!(scanned("'abc"), None);
        assert_eq!(scanned("F[a"), None);
        assert_eq!(scanned("SUM(a)"), Some(vec![w("SUM(a)", 1)]));
        assert_eq!(scanned("   "), None);

        assert_eq!(scanned("a:"), None);
        assert_eq!(scanned("[a]"), None);
    }

    #[test]
    fn positions_are_digits_with_an_optional_sign() {
        assert_eq!(name_position("1"), Some(0));
        assert_eq!(name_position("12"), Some(11));
        assert_eq!(name_position("0"), Some(-1));
        assert_eq!(name_position("+2"), Some(2));
        assert_eq!(name_position("-2"), Some(-2));
        assert_eq!(name_position("+"), None);
        assert_eq!(name_position("1a"), None);
        assert_eq!(name_position("a"), None);
        assert_eq!(name_position(""), None);
    }
}
