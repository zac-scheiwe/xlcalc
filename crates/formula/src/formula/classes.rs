use crate::formula::{CRef, Node, SheetRef};
use crate::legacy_single::ftab;
use smallvec::{smallvec, SmallVec};
use std::sync::OnceLock;
use xlcalc_core::Value;
use xlcalc_legacy_tables::legacy_ftab::Ftab;
use xlcalc_parser::ast::{BinOp, UnaryOp};

pub const MASK_OPERATOR: u32 = 7;

pub const MASK_NAME: u32 = 0x4f;

pub const MASK_RANGE: u32 = 8;

pub const MASK_REF_ARRAY: u32 = 0x48;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Class {
    Ref,

    Val,

    Arr,
}

#[derive(Clone, Copy)]
pub enum Kind {
    Call(Option<&'static Ftab>),

    RefToken { array_const: bool },

    Other,
}

pub fn ftab_of(id: crate::meta::FuncId) -> Option<&'static Ftab> {
    crate::meta::cls_at(usize::from(id)).ftab
}

pub fn arg_mask(f: Option<&Ftab>, i: usize) -> u32 {
    match f {
        Some(f) if !f.masks.is_empty() => {
            let i = if f.ifunc == 255 { i + 1 } else { i };
            f.masks[i.min(f.masks.len() - 1)]
        }
        _ => MASK_OPERATOR,
    }
}

pub fn takes_span(f: Option<&Ftab>) -> bool {
    f.is_some_and(|f| f.word8 & 0x8000_0000 != 0)
}

pub fn takes_long_text(f: Option<&Ftab>) -> bool {
    f.is_some_and(|f| f.word8 & 0x4000_0000 != 0)
}

fn keeps_ref(kind: Kind, mask: u32) -> bool {
    mask & 8 != 0
        && match kind {
            Kind::Call(f) => f.is_some_and(|f| f.flags & 8 != 0),

            Kind::RefToken { array_const } => !array_const,
            Kind::Other => false,
        }
}

pub fn walks(kind: Kind, mask: u32) -> bool {
    mask & 0x40 != 0 && !keeps_ref(kind, mask)
}

fn allowed(kind: Kind, mask: u32, array_entry: bool) -> bool {
    array_entry
        || mask & 7 == 0
        || match kind {
            Kind::Call(Some(f)) if matches!(f.ifunc, 639 | 640) => false,
            Kind::Call(Some(f)) => {
                if f.ifunc < 0x25b {
                    f.flags == 0x40
                } else {
                    f.flags & 0x40 != 0
                }
            }
            Kind::RefToken { array_const } => array_const,
            _ => false,
        }
}

#[derive(Clone, Copy, Debug)]
pub struct Anc {
    pub call: bool,

    pub marked0: bool,

    pub walks: bool,

    pub mask: u32,
}

fn skipped_in_walk(anc: &[Anc], q: usize, j: usize) -> bool {
    anc[q].marked0 || (q + 1..j).any(|k| anc[k].call && marked_before(anc, q, k))
}

fn marked_before(anc: &[Anc], q: usize, k: usize) -> bool {
    anc[k].marked0
        || anc[k].walks
        || (q + 1..k).any(|r| anc[r].walks && !skipped_in_walk(anc, r, k))
}

pub fn classify(kind: Kind, mask: u32, anc: &[Anc], array_entry: bool) -> Class {
    if keeps_ref(kind, mask) {
        return Class::Ref;
    }
    if mask & 0x40 != 0 && allowed(kind, mask, array_entry) {
        return Class::Arr;
    }
    let reached = (0..anc.len()).rev().any(|q| {
        anc[q].walks
            && allowed(kind, anc[q].mask, array_entry)
            && !skipped_in_walk(anc, q, anc.len())
    });
    if reached {
        Class::Arr
    } else {
        Class::Val
    }
}

pub fn ftab_of_name(name: &str) -> Option<&'static Ftab> {
    ftab(name)
}

pub fn ftab_call() -> Option<&'static Ftab> {
    static REC: OnceLock<Option<&'static Ftab>> = OnceLock::new();
    *REC.get_or_init(|| {
        xlcalc_legacy_tables::legacy_ftab::FTAB
            .iter()
            .find(|f| f.ifunc == 255)
    })
}

pub fn callee_mask() -> u32 {
    ftab_call().map_or(MASK_OPERATOR, |f| f.masks[0])
}

impl Anc {
    pub fn of(kind: Kind, mask: u32) -> Anc {
        Anc {
            call: matches!(kind, Kind::Call(_)),
            marked0: match kind {
                Kind::Call(Some(f)) => f.flags & 0x40 != 0,
                Kind::Call(None) => true,
                _ => false,
            },
            walks: walks(kind, mask),
            mask,
        }
    }
}

pub struct It<'a> {
    pub node: &'a Node,
    pub kind: Kind,
    pub mask: u32,
    pub parent: Option<usize>,
    pub kids: SmallVec<[usize; 4]>,
}

pub struct Tree<'a> {
    pub items: Vec<It<'a>>,
}

impl<'a> Tree<'a> {
    pub fn add(&mut self, node: &'a Node, mask: u32, parent: Option<usize>) -> usize {
        match node {
            Node::Paren(x) => return self.add(x, mask, parent),
            Node::Ws { node, .. } => return self.add(node, mask, parent),
            _ => {}
        }
        let (kind, kids): (Kind, SmallVec<[(&'a Node, u32); 4]>) = match node {
            Node::Lit(Value::Array(_)) => (Kind::RefToken { array_const: true }, SmallVec::new()),
            Node::Name { .. }
            | Node::Ref(..)
            | Node::StructRef { .. }
            | Node::DeadRef(_)
            | Node::Unsupported { .. } => (Kind::RefToken { array_const: false }, SmallVec::new()),
            Node::Unary(UnaryOp::Implicit, x) => {
                let single = ftab_of_name("SINGLE");
                (Kind::Call(single), smallvec![(&**x, arg_mask(single, 0))])
            }
            Node::Unary(_, x) | Node::Percent(x) => (Kind::Other, smallvec![(&**x, MASK_OPERATOR)]),
            Node::Spill(x) => {
                let f = ftab_of_name("ANCHORARRAY");
                (Kind::Call(f), smallvec![(&**x, arg_mask(f, 0))])
            }
            Node::Binary(op, a, b) => {
                let m = if matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union) {
                    MASK_RANGE
                } else {
                    MASK_OPERATOR
                };
                (Kind::Other, smallvec![(&**a, m), (&**b, m)])
            }
            Node::Func { id, args } => {
                let f = ftab_of(*id);
                (
                    Kind::Call(f),
                    args.iter()
                        .enumerate()
                        .map(|(i, a)| (a, arg_mask(f, i)))
                        .collect(),
                )
            }
            Node::NamedCall { args, .. } => {
                let f = ftab_call();
                (
                    Kind::Call(f),
                    args.iter()
                        .enumerate()
                        .map(|(i, a)| (a, arg_mask(f, i)))
                        .collect(),
                )
            }
            Node::Call { callee, args } => {
                let f = ftab_call();
                let mut k: SmallVec<[(&Node, u32); 4]> = smallvec![(&**callee, callee_mask())];
                k.extend(args.iter().enumerate().map(|(i, a)| (a, arg_mask(f, i))));
                (Kind::Call(f), k)
            }
            Node::Let { values, body, .. } => {
                let f = ftab_of_name("LET");
                let m = arg_mask(f, 1);
                let mut k: SmallVec<[(&Node, u32); 4]> = values.iter().map(|v| (v, m)).collect();
                k.push((&**body, m));
                (Kind::Call(f), k)
            }
            Node::Lambda(def) => {
                let f = ftab_of_name("LAMBDA");
                (
                    Kind::Call(f),
                    smallvec![(&def.body, arg_mask(f, def.params.len()))],
                )
            }
            _ => (Kind::Other, SmallVec::new()),
        };
        let at = self.items.len();
        self.items.push(It {
            node,
            kind,
            mask,
            parent,
            kids: SmallVec::new(),
        });
        for (k, m) in kids {
            let c = self.add(k, m, Some(at));
            self.items[at].kids.push(c);
        }
        at
    }

    pub fn anc_of(&self, i: usize) -> Anc {
        let it = &self.items[i];
        Anc::of(it.kind, it.mask)
    }

    pub fn class_at(&self, n: usize, top: usize) -> Class {
        self.class_in(n, top, false)
    }

    pub fn class_in(&self, n: usize, top: usize, array_entry: bool) -> Class {
        let mut chain: SmallVec<[Anc; 8]> = SmallVec::new();
        let mut p = if n == top { None } else { self.items[n].parent };
        while let Some(q) = p {
            chain.push(self.anc_of(q));
            p = if q == top { None } else { self.items[q].parent };
        }
        chain.reverse();
        let it = &self.items[n];
        classify(it.kind, it.mask, &chain, array_entry)
    }
}

pub type ClassTable = rustc_hash::FxHashMap<usize, Class>;

pub fn body_classes(root: &Node, mask: u32, array_entry: bool) -> ClassTable {
    crate::deep(|| {
        let mut t = Tree { items: Vec::new() };
        let r = t.add(root, mask, None);
        (0..t.items.len())
            .map(|n| {
                (
                    t.items[n].node as *const Node as usize,
                    t.class_in(n, r, array_entry),
                )
            })
            .collect()
    })
}

pub fn plain_cell_ref(node: &Node) -> bool {
    matches!(
        node,
        Node::Ref(
            SheetRef::Current | SheetRef::Own | SheetRef::Sheet(_),
            CRef::Cell { .. }
        )
    )
}

pub fn scalar_arithmetic(node: &Node, depth: u32) -> bool {
    if depth > 48 {
        return false;
    }
    match node {
        Node::Lit(Value::Array(_)) => false,
        Node::Lit(_) => true,
        Node::Paren(x) | Node::Percent(x) => scalar_arithmetic(x, depth + 1),
        Node::Ws { node, .. } => scalar_arithmetic(node, depth + 1),
        Node::Unary(UnaryOp::Neg | UnaryOp::Plus, x) => scalar_arithmetic(x, depth + 1),
        Node::Binary(op, a, b) => {
            !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union)
                && scalar_arithmetic(a, depth + 1)
                && scalar_arithmetic(b, depth + 1)
        }
        n => plain_cell_ref(n),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn record_bits() {
        let f = ftab_of_name;
        for n in ["SUM", "COUNT", "MODE", "NOT", "VSTACK", "TEXTJOIN", "RANK"] {
            assert!(takes_span(f(n)), "{n}");
        }
        for n in [
            "N", "ROWS", "ISREF", "SUBTOTAL", "INDEX", "IF", "FILTER", "MMULT",
        ] {
            assert!(!takes_span(f(n)), "{n}");
        }
        assert!(takes_long_text(f("LEN")) && takes_long_text(f("TEXT")));
        assert!(!takes_long_text(f("CODE")) && !takes_long_text(f("MATCH")));
    }
}
