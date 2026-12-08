use smallvec::SmallVec;
use std::collections::HashMap;
use std::sync::Arc;
use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
use xlcalc_formula::formula::classes::{
    self, body_classes, plain_cell_ref, scalar_arithmetic, Class, ClassTable, Kind, Tree,
};
use xlcalc_formula::formula::Node;
use xlcalc_formula::legacy_single as ls;
use xlcalc_parser::ast::{BinOp, Expr};

pub fn stored_classes(
    wb: crate::host::BookRef<'_>,
    fid: xlcalc_model::workbook::FormulaId,
    array_entry: bool,
) -> Arc<ClassTable> {
    let f = &wb.model.formula(fid).formula;
    f.dynamic
        .classes(array_entry, || {
            body_classes(&f.root, classes::MASK_OPERATOR, array_entry)
        })
        .clone()
}

fn check_ifunc(i: u16) -> bool {
    matches!(
        i,
        1 | 8 | 9 | 0x1d | 0x40 | 0x4e | 100..=102 | 0x167 | 0x1e0 | 0x24c..=0x24e | 0x275 | 0x27f
    )
}

#[derive(Default)]
struct ReplayMemo(std::cell::RefCell<HashMap<usize, Option<Arc<Expr>>>>);

#[derive(Default)]
pub struct ParseMemo(std::sync::Mutex<HashMap<String, Option<Arc<Expr>>>>);

pub fn expr_of(wb: crate::host::BookRef<'_>, host: CellAddr, node: &Node) -> Option<Arc<Expr>> {
    expr_of_uncached(wb, host, node)
}

fn expr_of_replay(
    memo: &ReplayMemo,
    wb: crate::host::BookRef<'_>,
    host: CellAddr,
    node: &Node,
) -> Option<Arc<Expr>> {
    let key = node as *const Node as usize;
    if let Some(hit) = memo.0.borrow().get(&key).cloned() {
        return hit;
    }
    let out = expr_of_uncached(wb, host, node);
    memo.0.borrow_mut().insert(key, out.clone());
    out
}

fn expr_of_uncached(
    wb: crate::host::BookRef<'_>,
    host: CellAddr,
    node: &Node,
) -> Option<Arc<Expr>> {
    let text = wb.print_node(node, host);
    let body = text.trim_start_matches('=');

    if body.len() > 200 {
        return xlcalc_parser::parse(body).ok().map(Arc::new);
    }
    let memo = &wb.calc.parse_memo.0;
    if let Some(hit) = memo
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .get(body)
        .cloned()
    {
        return hit;
    }
    let out = xlcalc_parser::parse(body).ok().map(Arc::new);
    let mut m = memo.lock().unwrap_or_else(|e| e.into_inner());
    if m.len() >= 4096 {
        m.clear();
    }
    m.insert(body.to_string(), out.clone());
    out
}

struct Machine<'a, 'b> {
    t: &'b Tree<'a>,
    wb: crate::host::BookRef<'b>,
    env: &'b xlcalc_model::legacy::LegacyEnv,
    host: CellAddr,
    top: usize,
    locals: HashMap<u32, u8>,
    need: bool,

    let_slot: bool,
    memo: &'b ReplayMemo,
}

impl Machine<'_, '_> {
    fn leaf(&self, n: usize) -> u8 {
        match self.t.items[n].node {
            Node::Local { slot, .. } => self.locals.get(slot).copied().unwrap_or(0),
            Node::Lit(Value::Number(x)) => ls::int_flags(*x),
            Node::Lit(Value::Array(_)) => 1,
            Node::Lit(_) | Node::Missing | Node::Unwritten | Node::DeadRef(_) => 0,
            node if plain_cell_ref(node) => 0,
            node => expr_of_replay(self.memo, self.wb, self.host, node)
                .map(|e| xlcalc_model::legacy::leaf_info(self.env, &e))
                .unwrap_or(0),
        }
    }

    fn can_multi(&self, n: usize) -> bool {
        let it = &self.t.items[n];
        match (it.kind, it.node) {
            (Kind::Call(Some(f)), _) => ls::can_return_multi(f),
            (Kind::Call(None), _) => true,
            (Kind::Other, Node::Binary(op, ..)) => {
                matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union)
            }

            (Kind::Other, Node::Local { .. }) => true,
            (Kind::Other, Node::Unary(..) | Node::Percent(_) | Node::Lit(_)) => false,
            (Kind::Other, _) => false,
            _ => true,
        }
    }

    fn info(&mut self, n: usize) -> u8 {
        let kids: SmallVec<[usize; 4]> = self.t.items[n].kids.clone();
        let mut ki: Vec<u8> = Vec::new();
        for (j, &k) in kids.iter().enumerate() {
            if let Node::Let { base, .. } = self.t.items[n].node {
                if j > 0 {
                    self.locals.insert(base + (j - 1) as u32, ki[j - 1]);
                }
            }
            let let_slot = matches!(self.t.items[n].node, Node::Let { .. })
                && matches!(self.t.items[k].node, Node::Local { .. });
            let saved = std::mem::replace(&mut self.let_slot, let_slot);
            let i = self.info(k);
            self.let_slot = saved;
            ki.push(i);
        }
        let it = &self.t.items[n];
        let raw = match (it.kind, it.node) {
            (Kind::Call(f), Node::Unary(..)) if f.is_some_and(|f| f.ifunc == 0x261) => 0,
            (_, Node::Let { values, base, .. }) => {
                for k in 0..values.len() {
                    self.locals
                        .insert(base + k as u32, ki.get(k).copied().unwrap_or(0));
                }
                ki.last().copied().unwrap_or(0)
            }
            (Kind::Call(_), Node::Lambda(_)) => 0,
            (Kind::Call(_), Node::NamedCall { .. } | Node::Call { .. }) => 3,
            (Kind::Call(Some(f)), _) => {
                let one_d = f.ifunc == 0x275 && kids.len() > 2 && {
                    let [a, b] = [1, 2].map(|j| {
                        expr_of_replay(self.memo, self.wb, self.host, self.t.items[kids[j]].node)
                            .and_then(|e| xlcalc_model::legacy::expr_one_dimensional(self.env, &e))
                    });
                    a.is_some() && a == b
                };
                ls::call_flags(f, &ki, one_d)
            }
            (Kind::Call(None), _) => 3,
            (_, Node::Binary(op, ..)) => match op {
                BinOp::Range | BinOp::Union => ls::range_flags(ki[0], ki[1], false),
                BinOp::Intersect => ls::range_flags(ki[0], ki[1], true),
                _ => ls::operator_flags(&ki),
            },
            (_, Node::Unary(..) | Node::Percent(_)) => ls::operator_flags(&ki),
            _ => self.leaf(n),
        };
        let cls = self.t.class_at(n, self.top);

        let own = !(self.let_slot && matches!(it.node, Node::Local { .. }));
        if own
            && cls == Class::Val
            && raw & 3 != 0
            && (self.can_multi(n) || matches!(it.kind, Kind::Call(Some(_))))
        {
            self.need = true;
            0
        } else {
            raw
        }
    }
}

fn simple(
    t: &Tree,
    memo: &ReplayMemo,
    wb: crate::host::BookRef<'_>,
    env: &xlcalc_model::legacy::LegacyEnv,
    host: CellAddr,
    n: usize,
) -> bool {
    let it = &t.items[n];
    if t.class_at(n, n) != Class::Val {
        return false;
    }
    match (it.kind, it.node) {
        (Kind::Call(_), Node::Let { .. }) => {
            let mut m = Machine {
                t,
                wb,
                env,
                host,
                top: n,
                locals: HashMap::new(),
                need: false,
                let_slot: false,
                memo,
            };
            m.info(n) & 3 != 0
        }
        (Kind::Call(Some(f)), _) => match f.ifunc {
            0x261 => false,
            0xff | 0x264 => true,
            _ => f.flags & 0x60648 != 0,
        },
        (Kind::Call(None), _) => true,
        (Kind::Other, _) => false,
        (_, node) => {
            let m = Machine {
                t,
                wb,
                env,
                host,
                top: n,
                locals: HashMap::new(),
                need: false,
                let_slot: false,
                memo,
            };
            match node {
                Node::Lit(Value::Array(_)) => true,
                node if plain_cell_ref(node) => false,

                _ => match expr_of_replay(memo, wb, host, node)
                    .and_then(|e| xlcalc_model::legacy::name_root_can_multi(env, &e))
                {
                    Some(multi) => multi,
                    None => m.leaf(n) & 3 != 0,
                },
            }
        }
    }
}

fn determine(
    t: &Tree,
    memo: &ReplayMemo,
    wb: crate::host::BookRef<'_>,
    env: &xlcalc_model::legacy::LegacyEnv,
    host: CellAddr,
    c: usize,
) -> bool {
    let it = &t.items[c];
    if it
        .parent
        .is_some_and(|p| matches!(t.items[p].kind, Kind::Call(Some(f)) if f.ifunc == 0x261))
    {
        return false;
    }
    if let Kind::Call(Some(f)) = it.kind {
        if check_ifunc(f.ifunc) {
            if matches!(f.ifunc, 8 | 9 | 0x24e | 0x1e0) && it.mask & 7 == 0 {
                return false;
            }
            return machine(t, memo, wb, env, host, c);
        }
    }
    simple(t, memo, wb, env, host, c)
}

fn machine(
    t: &Tree,
    memo: &ReplayMemo,
    wb: crate::host::BookRef<'_>,
    env: &xlcalc_model::legacy::LegacyEnv,
    host: CellAddr,
    c: usize,
) -> bool {
    let mut m = Machine {
        t,
        wb,
        env,
        host,
        top: c,
        locals: HashMap::new(),
        need: false,
        let_slot: false,
        memo,
    };
    m.info(c);
    m.need
}

fn post(t: &Tree, n: usize, out: &mut Vec<usize>) {
    for &k in &t.items[n].kids {
        post(t, k, out);
    }
    out.push(n);
}

pub fn f_dynamic(wb: crate::host::BookRef<'_>, host: CellAddr) -> bool {
    let Some(fid) = wb.model.formula_at(host) else {
        return false;
    };

    if wb.model.cold(fid).legacy_entry || wb.model.formula(fid).array.is_some() {
        return false;
    }
    root_flips(wb, host, &wb.model.formula(fid).formula.root)
}

pub fn root_flips(wb: crate::host::BookRef<'_>, host: CellAddr, root: &Node) -> bool {
    if scalar_arithmetic(root, 0) {
        return false;
    }
    root_flips_full(wb, host, root)
}

pub fn root_flips_full(wb: crate::host::BookRef<'_>, host: CellAddr, root: &Node) -> bool {
    xlcalc_model::deep(|| {
        let mut t = Tree { items: Vec::new() };
        let r = t.add(root, classes::MASK_OPERATOR, None);
        let mut order = Vec::new();
        post(&t, r, &mut order);
        let memo = ReplayMemo::default();
        let env = xlcalc_model::legacy::LegacyEnv::info(wb.model, host);
        order
            .iter()
            .any(|&c| determine(&t, &memo, wb, &env, host, c))
            || machine(&t, &memo, wb, &env, host, r)
    })
}

pub fn cached(wb: crate::host::BookRef<'_>, host: CellAddr) -> bool {
    let Some(fid) = wb.model.formula_at(host) else {
        return false;
    };
    cached_of(wb, fid, host)
}

pub fn cached_of(
    wb: crate::host::BookRef<'_>,
    fid: xlcalc_model::workbook::FormulaId,
    host: CellAddr,
) -> bool {
    let cell = wb.model.formula(fid);
    if let Some(v) = cell.formula.dynamic.get() {
        return v;
    }
    let v = f_dynamic(wb, host);
    cell.formula.dynamic.set(v);
    v
}
