pub mod classes;

use std::sync::Arc;
use xlcalc_parser::strip_prefixes;

use crate::meta::{self, FuncId};
use xlcalc_core::address::{SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::{Array, Text, Value, XlError};
use xlcalc_parser::ast::{self, ArrayItem, BinOp, Expr, RefKind, SheetSpec, UnaryOp};

pub const EXT_BASE: u32 = 0x4000_0000;

pub const TABLE_FN: &str = "\u{1}TABLE";

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Rc {
    pub v: i32,
    pub abs: bool,
}

impl Rc {
    #[inline]
    pub fn resolve(self, host: u32, max: u32, wrap: bool) -> Option<u32> {
        if self.abs {
            return Some(self.v as u32);
        }
        let x = host as i64 + self.v as i64;
        if wrap {
            Some(x.rem_euclid(max as i64) as u32)
        } else if (0..max as i64).contains(&x) {
            Some(x as u32)
        } else {
            None
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum CRef {
    Cell { row: Rc, col: Rc },
    Area { r0: Rc, c0: Rc, r1: Rc, c1: Rc },
    Cols { c0: Rc, c1: Rc },
    Rows { r0: Rc, r1: Rc },
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum SheetRef {
    Current,

    Own,
    Sheet(SheetId),

    Span(SheetId, SheetId),

    Missing(Text),
}

#[derive(Debug)]
pub struct LambdaDef {
    pub params: Vec<Text>,

    pub required: usize,
    pub base: u32,
    pub body: Node,
}

#[derive(Debug)]
pub enum Node {
    Lit(Value),
    Ref(SheetRef, CRef),

    Name {
        key: Text,
        display: Text,
        sheet: Option<SheetRef>,
    },

    Local {
        slot: u32,
        name: Text,
    },
    Unary(UnaryOp, Box<Node>),
    Percent(Box<Node>),
    Spill(Box<Node>),
    Binary(BinOp, Box<Node>, Box<Node>),
    Paren(Box<Node>),

    MemErr(XlError, Box<Node>),
    Func {
        id: FuncId,
        args: Vec<Node>,
    },

    NamedCall {
        key: Text,
        display: Text,
        args: Vec<Node>,
    },

    Call {
        callee: Box<Node>,
        args: Vec<Node>,
    },
    Let {
        names: Vec<Text>,
        values: Vec<Node>,
        body: Box<Node>,
        base: u32,
    },
    Lambda(Arc<LambdaDef>),
    Missing,

    Unwritten,

    Unsupported {
        text: Text,
        error: XlError,
    },

    DeadRef(SheetRef),

    StructRef {
        table: Text,
        implicit: bool,
        spec: crate::tspec::Spec,
    },

    Ws {
        before: Text,
        after: Text,
        node: Box<Node>,
    },
}

impl Clone for Node {
    fn clone(&self) -> Node {
        crate::deep(|| self.clone_inner())
    }
}

impl Node {
    fn clone_inner(&self) -> Node {
        match self {
            Node::Lit(v) => Node::Lit(v.clone()),
            Node::Ref(s, c) => Node::Ref(s.clone(), *c),
            Node::Name {
                key,
                display,
                sheet,
            } => Node::Name {
                key: key.clone(),
                display: display.clone(),
                sheet: sheet.clone(),
            },
            Node::Local { slot, name } => Node::Local {
                slot: *slot,
                name: name.clone(),
            },
            Node::Unary(op, x) => Node::Unary(*op, x.clone()),
            Node::Percent(x) => Node::Percent(x.clone()),
            Node::Spill(x) => Node::Spill(x.clone()),
            Node::Binary(op, a, b) => Node::Binary(*op, a.clone(), b.clone()),
            Node::Paren(x) => Node::Paren(x.clone()),
            Node::MemErr(e, x) => Node::MemErr(*e, x.clone()),
            Node::Func { id, args } => Node::Func {
                id: *id,
                args: args.clone(),
            },
            Node::NamedCall { key, display, args } => Node::NamedCall {
                key: key.clone(),
                display: display.clone(),
                args: args.clone(),
            },
            Node::Call { callee, args } => Node::Call {
                callee: callee.clone(),
                args: args.clone(),
            },
            Node::Let {
                names,
                values,
                body,
                base,
            } => Node::Let {
                names: names.clone(),
                values: values.clone(),
                body: body.clone(),
                base: *base,
            },
            Node::Lambda(d) => Node::Lambda(d.clone()),
            Node::Missing => Node::Missing,
            Node::Unwritten => Node::Unwritten,
            Node::Unsupported { text, error } => Node::Unsupported {
                text: text.clone(),
                error: *error,
            },
            Node::DeadRef(s) => Node::DeadRef(s.clone()),
            Node::StructRef {
                table,
                implicit,
                spec,
            } => Node::StructRef {
                table: table.clone(),
                implicit: *implicit,
                spec: spec.clone(),
            },
            Node::Ws {
                before,
                after,
                node,
            } => Node::Ws {
                before: before.clone(),
                after: after.clone(),
                node: node.clone(),
            },
        }
    }
}

impl Node {
    pub fn unwrap_ws(&self) -> &Node {
        match self {
            Node::Ws { node, .. } => node.unwrap_ws(),
            n => n,
        }
    }
}

#[derive(Debug)]
pub struct Formula {
    pub root: Node,

    pub volatile: bool,

    pub dynamic: DynFlag,

    pub summary: crate::refsum::Lazy,
}

impl Formula {
    pub fn summary(&self) -> &crate::refsum::Summary {
        self.summary.get(&self.root)
    }

    #[inline]
    pub fn is_table(&self) -> bool {
        self.summary.table_flag(|| {
            static ID: std::sync::OnceLock<Option<crate::meta::FuncId>> =
                std::sync::OnceLock::new();
            let table = *ID.get_or_init(|| crate::meta::lookup(TABLE_FN));
            matches!(&self.root, Node::Func { id, .. } if Some(*id) == table)
        })
    }
}

#[derive(Debug, Default)]
pub struct DynFlag(
    std::sync::atomic::AtomicU8,
    [std::sync::OnceLock<std::sync::Arc<classes::ClassTable>>; 2],
    pub std::sync::atomic::AtomicU8,
    std::sync::OnceLock<Box<[NameSlot]>>,
    std::sync::atomic::AtomicU8,
    std::sync::atomic::AtomicU64,
);

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum NameFast {
    Num(f64),

    Ref(SheetId, xlcalc_core::address::Rect),

    Slow,
}

#[derive(Debug)]
#[repr(align(64))]
struct NameSlot {
    key: Text,

    seq: std::sync::atomic::AtomicU32,
    sheet: std::sync::atomic::AtomicU32,
    names: std::sync::atomic::AtomicUsize,
    epoch: std::sync::atomic::AtomicU64,

    tag: std::sync::atomic::AtomicU64,
    a: std::sync::atomic::AtomicU64,
    b: std::sync::atomic::AtomicU64,
}

impl NameSlot {
    fn new(key: Text) -> Self {
        use std::sync::atomic::{AtomicU32, AtomicU64, AtomicUsize};
        Self {
            key,
            seq: AtomicU32::new(0),
            sheet: AtomicU32::new(0),
            names: AtomicUsize::new(0),
            epoch: AtomicU64::new(0),
            tag: AtomicU64::new(0),
            a: AtomicU64::new(0),
            b: AtomicU64::new(0),
        }
    }

    #[inline]
    fn read(&self, stamp: (usize, u64, SheetId)) -> Option<NameFast> {
        use std::sync::atomic::{fence, Ordering::*};
        let s1 = self.seq.load(Acquire);
        if s1 & 1 != 0 {
            return None;
        }
        let names = self.names.load(Relaxed);
        let epoch = self.epoch.load(Relaxed);
        let sheet = self.sheet.load(Relaxed);
        let tag = self.tag.load(Relaxed);
        let a = self.a.load(Relaxed);
        let b = self.b.load(Relaxed);
        fence(Acquire);
        if self.seq.load(Relaxed) != s1 || (names, epoch, SheetId(sheet)) != stamp {
            return None;
        }
        let lo = |w: u64| w as u32;
        let hi = |w: u64| (w >> 32) as u32;
        match lo(tag) {
            1 => Some(NameFast::Num(f64::from_bits(a))),
            2 => Some(NameFast::Ref(
                SheetId(hi(tag)),
                xlcalc_core::address::Rect {
                    r0: lo(a),
                    c0: hi(a),
                    r1: lo(b),
                    c1: hi(b),
                },
            )),
            3 => Some(NameFast::Slow),
            _ => None,
        }
    }

    fn write(&self, stamp: (usize, u64, SheetId), r: NameFast) {
        use std::sync::atomic::{fence, Ordering::*};
        let s = self.seq.load(Relaxed);
        if s & 1 != 0
            || self
                .seq
                .compare_exchange(s, s.wrapping_add(1), Acquire, Relaxed)
                .is_err()
        {
            return;
        }
        fence(Release);
        let pair = |lo: u32, hi: u32| u64::from(lo) | (u64::from(hi) << 32);
        let (tag, a, b) = match r {
            NameFast::Num(x) => (1, x.to_bits(), 0),
            NameFast::Ref(id, rect) => (
                pair(2, id.0),
                pair(rect.r0, rect.c0),
                pair(rect.r1, rect.c1),
            ),
            NameFast::Slow => (3, 0, 0),
        };
        self.names.store(stamp.0, Relaxed);
        self.epoch.store(stamp.1, Relaxed);
        self.sheet.store(stamp.2 .0, Relaxed);
        self.tag.store(tag, Relaxed);
        self.a.store(a, Relaxed);
        self.b.store(b, Relaxed);
        self.seq.store(s.wrapping_add(2), Release);
    }
}

impl DynFlag {
    pub fn get(&self) -> Option<bool> {
        match self.0.load(std::sync::atomic::Ordering::Relaxed) & 3 {
            0 => None,
            v => Some(v == 2),
        }
    }
    pub fn set(&self, v: bool) {
        let bits = if v { 2 } else { 1 };
        self.0
            .try_update(
                std::sync::atomic::Ordering::Relaxed,
                std::sync::atomic::Ordering::Relaxed,
                |old| Some((old & !3) | bits),
            )
            .ok();
    }

    fn named_call(&self, root: &Node) -> bool {
        match (self.0.load(std::sync::atomic::Ordering::Relaxed) >> 2) & 3 {
            0 => {
                let mut found = false;
                walk(root, &mut |n| {
                    found = found || matches!(n, Node::NamedCall { .. })
                });
                self.0.fetch_or(
                    if found { 8 } else { 4 },
                    std::sync::atomic::Ordering::Relaxed,
                );
                found
            }
            v => v == 2,
        }
    }
}

impl DynFlag {
    pub fn classes(
        &self,
        array_entry: bool,
        make: impl FnOnce() -> classes::ClassTable,
    ) -> &std::sync::Arc<classes::ClassTable> {
        self.1[usize::from(array_entry)].get_or_init(|| std::sync::Arc::new(make()))
    }

    fn huge_candidate(&self, root: &Node) -> bool {
        fn walk(n: &Node) -> bool {
            match n {
                Node::Ref(SheetRef::Missing(_), _) => true,
                Node::Unary(_, a) | Node::Percent(a) | Node::Paren(a) => walk(a),
                Node::Binary(_, a, b) => walk(a) || walk(b),
                _ => false,
            }
        }
        match (self.0.load(std::sync::atomic::Ordering::Relaxed) >> 4) & 3 {
            0 => {
                let found = walk(root);
                self.0.fetch_or(
                    if found { 32 } else { 16 },
                    std::sync::atomic::Ordering::Relaxed,
                );
                found
            }
            v => v == 2,
        }
    }

    pub fn tree_bit(&self, make: impl FnOnce() -> bool) -> bool {
        match (self.0.load(std::sync::atomic::Ordering::Relaxed) >> 6) & 3 {
            0 => {
                let found = make();
                self.0.fetch_or(
                    if found { 128 } else { 64 },
                    std::sync::atomic::Ordering::Relaxed,
                );
                found
            }
            v => v == 2,
        }
    }

    #[inline]
    pub fn shape(&self, make: impl FnOnce() -> u8) -> u8 {
        match self.4.load(std::sync::atomic::Ordering::Relaxed) {
            0 => {
                let bits = make() & 0x7f;
                self.4
                    .store(bits | 0x80, std::sync::atomic::Ordering::Relaxed);
                bits
            }
            v => v & 0x7f,
        }
    }

    #[inline]
    pub fn host_bits(&self, stamp: u64, make: impl FnOnce() -> u8) -> u8 {
        use std::sync::atomic::Ordering::Relaxed;
        debug_assert!(stamp != 0 && stamp & 7 == 0);
        let w = self.5.load(Relaxed);
        if w & !7 == stamp {
            return (w & 7) as u8;
        }
        let bits = make() & 7;
        self.5.store(stamp | u64::from(bits), Relaxed);
        bits
    }
}

impl Formula {
    pub fn huge_candidate(&self) -> bool {
        self.dynamic.huge_candidate(&self.root)
    }

    pub fn has_named_call(&self) -> bool {
        self.dynamic.named_call(&self.root)
    }
}

impl Clone for DynFlag {
    fn clone(&self) -> Self {
        Self(
            std::sync::atomic::AtomicU8::new(self.0.load(std::sync::atomic::Ordering::Relaxed) & 3),
            Default::default(),
            Default::default(),
            Default::default(),
            Default::default(),
            Default::default(),
        )
    }
}

impl DynFlag {
    pub fn name_slots_at(&self) -> Option<(*const u8, usize)> {
        let slots = self.3.get()?;
        Some((slots.as_ptr().cast(), slots.len()))
    }
}

impl Formula {
    #[inline]
    pub fn name_fast(
        &self,
        stamp: (usize, u64, SheetId),
        key: &Text,
        make: impl FnOnce() -> NameFast,
    ) -> NameFast {
        let slots = self.dynamic.3.get_or_init(|| {
            let mut v = Vec::new();
            walk(&self.root, &mut |n| {
                if let Node::Name {
                    key, sheet: None, ..
                } = n
                {
                    v.push(NameSlot::new(key.clone()));
                }
            });
            v.into_boxed_slice()
        });
        let slot = slots
            .iter()
            .find(|s| Arc::ptr_eq(&s.key, key))
            .or_else(|| slots.iter().find(|s| *s.key == **key));
        if let Some(r) = slot.and_then(|s| s.read(stamp)) {
            return r;
        }
        let r = make();
        if let Some(s) = slot {
            s.write(stamp, r);
        }
        r
    }
}

pub trait SheetResolver {
    fn sheet_id(&self, name: &str) -> Option<SheetId>;

    fn is_chart_sheet(&self, _id: SheetId) -> bool {
        false
    }

    fn ext_sheet(&self, _book: &str, _sheet: &str) -> Option<SheetId> {
        None
    }

    fn ext_book(&self, _book: &str) -> bool {
        false
    }

    fn ext_name(&self, sheet: SheetRef, _name: &str) -> SheetRef {
        sheet
    }

    fn table(&self, name: Option<&str>) -> Option<(String, Vec<String>)>;

    fn bind_function(&self, _name: &str) -> Option<String> {
        None
    }

    fn macro_host(&self) -> bool {
        false
    }

    fn name_exists(&self, _name: &str) -> bool {
        false
    }
}

#[derive(Clone, Copy, Default, Debug, PartialEq, Eq)]
pub struct CompileMode {
    pub force_macro: bool,

    pub no_bang: bool,

    pub name_bang: bool,

    pub name_context: bool,
}

pub struct CompileCtx<'a> {
    pub sheets: &'a dyn SheetResolver,
    pub host_row: u32,
    pub host_col: u32,

    pub keep_corners: bool,
    pub mode: CompileMode,
}

struct Compiler<'a> {
    cx: &'a CompileCtx<'a>,
    scope: Vec<Text>,
    volatile: bool,

    refused: std::cell::Cell<bool>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct CompileError(pub String);

impl std::fmt::Display for CompileError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for CompileError {}

pub fn compile(expr: &Expr, cx: &CompileCtx) -> Result<Formula, CompileError> {
    let mut c = Compiler {
        cx,
        scope: Vec::new(),
        volatile: false,
        refused: std::cell::Cell::new(false),
    };
    let root = c.node(expr)?;
    if c.refused.get() {
        return Err(CompileError("no such sheet in the linked workbook".into()));
    }
    Ok(Formula {
        root,
        volatile: c.volatile,
        dynamic: DynFlag::default(),
        summary: Default::default(),
    })
}

fn upper(s: &str) -> Text {
    xlcalc_core::text::name_key(s).into()
}

impl<'a> Compiler<'a> {
    fn rc_row(&self, c: ast::Coord) -> Rc {
        if c.abs {
            Rc {
                v: c.index as i32,
                abs: true,
            }
        } else {
            Rc {
                v: c.index as i32 - self.cx.host_row as i32,
                abs: false,
            }
        }
    }

    fn rc_col(&self, c: ast::Coord) -> Rc {
        if c.abs {
            Rc {
                v: c.index as i32,
                abs: true,
            }
        } else {
            Rc {
                v: c.index as i32 - self.cx.host_col as i32,
                abs: false,
            }
        }
    }

    fn sheet(&self, spec: &Option<SheetSpec>) -> SheetRef {
        match spec {
            None => SheetRef::Current,
            Some(SheetSpec::Single(n)) if n.is_empty() => {
                if self.cx.mode.no_bang || !(self.cx.mode.name_bang || self.cx.sheets.macro_host())
                {
                    self.refused.set(true);
                }
                SheetRef::Own
            }
            Some(SheetSpec::Single(n)) => match self.cx.sheets.sheet_id(n) {
                Some(id) if !self.cx.sheets.is_chart_sheet(id) => SheetRef::Sheet(id),
                _ => {
                    self.cx.sheets.ext_book(n);
                    SheetRef::Missing(n.as_str().into())
                }
            },
            Some(SheetSpec::Range(a, b)) => {
                let spelled = b
                    .strip_prefix('[')
                    .and_then(|r| r.split_once(']'))
                    .filter(|(y, y2)| y == y2)
                    .map(|(y, _)| y);
                let forced = spelled.is_some();
                let b = spelled.unwrap_or(b.as_str());
                match (self.cx.sheets.sheet_id(a), self.cx.sheets.sheet_id(b)) {
                    (Some(_), Some(_)) if forced => {
                        SheetRef::Missing(format!("{a}:[{b}]{b}").into())
                    }
                    (Some(x), Some(y)) if x == y => SheetRef::Sheet(x),
                    (Some(x), Some(y)) => SheetRef::Span(x, y),
                    _ => SheetRef::Missing(format!("{a}:[{b}]{b}").into()),
                }
            }
            Some(SheetSpec::External { book, sheet }) => {
                if sheet.is_none() {
                    if book.bytes().all(|b| b.is_ascii_digit()) {
                        return SheetRef::Missing(format!("\u{3}{book}").into());
                    }
                    self.refused.set(true);
                }
                if let Some((s1, s2)) = sheet.as_deref().and_then(|s| s.split_once(':')) {
                    let a = self.cx.sheets.ext_sheet(book, s1);
                    let b = self.cx.sheets.ext_sheet(book, s2);
                    return match (a, b) {
                        (Some(x), Some(y)) if x == y => SheetRef::Sheet(x),
                        (Some(x), Some(y)) => SheetRef::Span(x, y),
                        _ => {
                            self.refused.set(true);
                            SheetRef::Missing(book.as_str().into())
                        }
                    };
                }
                match self
                    .cx
                    .sheets
                    .ext_sheet(book, sheet.as_deref().unwrap_or(""))
                {
                    Some(id) => SheetRef::Sheet(id),
                    None => {
                        self.refused.set(true);
                        SheetRef::Missing(book.as_str().into())
                    }
                }
            }
        }
    }

    fn cref(&self, kind: &RefKind) -> CRef {
        let keep = self.cx.keep_corners;
        let ord = |a: ast::Coord, b: ast::Coord| {
            if a.index > b.index && !keep {
                (b, a)
            } else {
                (a, b)
            }
        };
        let kind = &match *kind {
            RefKind::Area { r0, c0, r1, c1 } => {
                let (r0, r1) = ord(r0, r1);
                let (c0, c1) = ord(c0, c1);
                RefKind::Area { r0, c0, r1, c1 }
            }
            RefKind::Cols { c0, c1 } => {
                let (c0, c1) = ord(c0, c1);
                RefKind::Cols { c0, c1 }
            }
            RefKind::Rows { r0, r1 } => {
                let (r0, r1) = ord(r0, r1);
                RefKind::Rows { r0, r1 }
            }
            k => k,
        };
        match *kind {
            RefKind::Cell { row, col } => CRef::Cell {
                row: self.rc_row(row),
                col: self.rc_col(col),
            },

            RefKind::Area { r0, c0, r1, c1 }
                if r0.index.min(r1.index) == 0
                    && r0.index.max(r1.index) == MAX_ROWS - 1
                    && r0.abs
                    && r1.abs =>
            {
                if c0.index.min(c1.index) == 0 && c0.index.max(c1.index) == MAX_COLS - 1 {
                    CRef::Rows {
                        r0: self.rc_row(r0),
                        r1: self.rc_row(r1),
                    }
                } else {
                    CRef::Cols {
                        c0: self.rc_col(c0),
                        c1: self.rc_col(c1),
                    }
                }
            }
            RefKind::Area { r0, c0, r1, c1 }
                if c0.index.min(c1.index) == 0
                    && c0.index.max(c1.index) == MAX_COLS - 1
                    && c0.abs
                    && c1.abs =>
            {
                CRef::Rows {
                    r0: self.rc_row(r0),
                    r1: self.rc_row(r1),
                }
            }
            RefKind::Area { r0, c0, r1, c1 } => CRef::Area {
                r0: self.rc_row(r0),
                c0: self.rc_col(c0),
                r1: self.rc_row(r1),
                c1: self.rc_col(c1),
            },
            RefKind::Cols { c0, c1 } => CRef::Cols {
                c0: self.rc_col(c0),
                c1: self.rc_col(c1),
            },
            RefKind::Rows { r0, r1 } => CRef::Rows {
                r0: self.rc_row(r0),
                r1: self.rc_row(r1),
            },
        }
    }

    fn local_range_ends(&self, kind: &RefKind) -> Option<(u32, u32)> {
        if self.scope.is_empty() {
            return None;
        }
        let (n0, n1) = match kind {
            RefKind::Cols { c0, c1 } if !c0.abs && !c1.abs => (
                xlcalc_core::address::col_to_letters(c0.index),
                xlcalc_core::address::col_to_letters(c1.index),
            ),
            RefKind::Area { r0, c0, r1, c1 } if !r0.abs && !c0.abs && !r1.abs && !c1.abs => {
                (cell_name(r0.index, c0.index), cell_name(r1.index, c1.index))
            }
            _ => return None,
        };
        Some((self.local(&n0)?, self.local(&n1)?))
    }

    fn local(&self, name: &str) -> Option<u32> {
        let key = xlcalc_core::text::name_key(strip_prefixes(name));
        self.scope
            .iter()
            .rposition(|s| xlcalc_core::text::name_key(s) == key)
            .map(|i| i as u32)
    }

    fn field_node(&self, x: Node, field: &str) -> Node {
        Node::Func {
            id: meta::lookup(meta::FIELD_FN).expect("field function"),
            args: vec![x, Node::Lit(Value::text(field))],
        }
    }

    fn dotted_name(&self, e: &Expr) -> Option<String> {
        let mut segs = Vec::new();
        let mut cur = e;
        while let Expr::Field { expr, field } = cur {
            segs.push(field.as_str());
            cur = expr;
        }
        let Expr::Ref { sheet: None, kind } = cur else {
            return None;
        };
        let mut name = xlcalc_parser::print::print(&Expr::Ref {
            sheet: None,
            kind: *kind,
        });
        for f in segs.iter().rev() {
            name.push_str(f);
        }
        self.cx.sheets.name_exists(&name).then_some(name)
    }

    fn nodes(&mut self, args: &[Expr]) -> Result<Vec<Node>, CompileError> {
        args.iter().map(|a| self.node(a)).collect()
    }

    fn node(&mut self, e: &Expr) -> Result<Node, CompileError> {
        crate::deep(|| self.node_inner(e))
    }

    fn node_inner(&mut self, e: &Expr) -> Result<Node, CompileError> {
        Ok(match e {
            Expr::Number(n) => Node::Lit(Value::Number(*n)),
            Expr::Text(s) => {
                if s.encode_utf16().count() > 255 {
                    return Err(CompileError(
                        "text values in formulas are limited to 255 characters".into(),
                    ));
                }
                Node::Lit(Value::Text(s.as_str().into()))
            }
            Expr::Bool(b) => Node::Lit(Value::Bool(*b)),
            Expr::Error(err) => Node::Lit(Value::Error(*err)),
            Expr::DeadRef(sheet) => Node::DeadRef(self.sheet(&Some(sheet.clone()))),
            Expr::DeadTable { sheet, text } => Node::Unsupported {
                text: format!("{}{text}", xlcalc_parser::print::sheet_spec_text(sheet)).into(),
                error: XlError::REF,
            },
            Expr::Array(rows) => {
                let r = rows.len() as u32;
                let c = rows[0].len() as u32;
                if rows
                    .iter()
                    .flatten()
                    .any(|it| matches!(it, ArrayItem::Text(s) if s.encode_utf16().count() > 255))
                {
                    return Err(CompileError(
                        "text values in formulas are limited to 255 characters".into(),
                    ));
                }
                let data = rows
                    .iter()
                    .flatten()
                    .map(|it| match it {
                        ArrayItem::Number(n) => Value::Number(*n),
                        ArrayItem::Text(s) => Value::Text(s.as_str().into()),
                        ArrayItem::Bool(b) => Value::Bool(*b),
                        ArrayItem::Error(e) => Value::Error(*e),
                    })
                    .collect();

                Node::Lit(Array::new(r, c, data).into_value())
            }

            Expr::Ref { sheet: None, kind } if self.local_range_ends(kind).is_some() => {
                let (l, r) = self.local_range_ends(kind).unwrap();
                let mk = |slot: u32, s: &Self| Node::Local {
                    slot,
                    name: s.scope[slot as usize].clone(),
                };
                Node::Binary(BinOp::Range, Box::new(mk(l, self)), Box::new(mk(r, self)))
            }
            Expr::Ref {
                sheet: None,
                kind: RefKind::Cell { row, col },
            } if !self.scope.is_empty()
                && !row.abs
                && !col.abs
                && self.local(&cell_name(row.index, col.index)).is_some() =>
            {
                let slot = self.local(&cell_name(row.index, col.index)).unwrap();
                Node::Local {
                    slot,
                    name: self.scope[slot as usize].clone(),
                }
            }

            Expr::Ref {
                sheet: Some(SheetSpec::Range(a, b)),
                kind,
            } if self.cx.sheets.sheet_id(a).is_none()
                && self.cx.sheets.sheet_id(b).is_some()
                && self.local(a).is_some() =>
            {
                let slot = self.local(a).unwrap();
                let left = Node::Local {
                    slot,
                    name: self.scope[slot as usize].clone(),
                };
                let right = Node::Ref(
                    self.sheet(&Some(SheetSpec::Single(b.clone()))),
                    self.cref(kind),
                );
                Node::Binary(BinOp::Range, Box::new(left), Box::new(right))
            }
            Expr::Ref { sheet, kind } => Node::Ref(self.sheet(sheet), self.cref(kind)),
            Expr::Name { sheet, name } => {
                if sheet.is_none() {
                    if let Some(slot) = self.local(name) {
                        return Ok(Node::Local {
                            slot,
                            name: self.scope[slot as usize].clone(),
                        });
                    }

                    if let Some((base, rest)) = name.split_once('.') {
                        if let Some(slot) = self.local(base) {
                            let mut node = Node::Local {
                                slot,
                                name: self.scope[slot as usize].clone(),
                            };
                            for seg in rest.split('.') {
                                if seg.is_empty()
                                    || !seg.chars().all(|c| c.is_alphanumeric() || c == '_')
                                    || seg.starts_with('_')
                                {
                                    return Err(CompileError("invalid field name".into()));
                                }
                                node = self.field_node(node, &format!(".{seg}"));
                            }
                            return Ok(node);
                        }
                    }
                }
                if sheet.is_none() && xlcalc_parser::starts_like_r1c1(name) {
                    return Err(CompileError("not a valid name".into()));
                }
                if sheet.is_none() {
                    if let Some((tname, _)) = self.cx.sheets.table(Some(name)) {
                        let spec = crate::tspec::Spec {
                            items: crate::tspec::Items::DATA,
                            ..Default::default()
                        };
                        return Ok(Node::StructRef {
                            table: tname.as_str().into(),
                            implicit: false,
                            spec,
                        });
                    }
                }
                let sheet = sheet.as_ref().map(|s| {
                    let sheet = self.sheet(&Some(s.clone()));
                    self.cx.sheets.ext_name(sheet, &upper(name))
                });
                Node::Name {
                    key: upper(name),
                    display: name.as_str().into(),
                    sheet,
                }
            }
            Expr::StructRef { table, spec } => self.struct_ref(table.as_deref(), spec)?,
            Expr::Func { name, args } => self.func(name, args)?,
            Expr::Call { callee, args } => {
                if !meta::can_be_called(callee) {
                    return Err(CompileError(
                        "the called expression is not a function".into(),
                    ));
                }
                let callee = Box::new(self.node(callee)?);
                Node::Call {
                    callee,
                    args: self.nodes(args)?,
                }
            }
            Expr::Unary { op, expr } => Node::Unary(*op, Box::new(self.node(expr)?)),
            Expr::Percent(x) => Node::Percent(Box::new(self.node(x)?)),
            Expr::Spill(x) => {
                if !meta::is_reference_expr(x) {
                    return Err(CompileError("`#` needs a reference".into()));
                }
                Node::Spill(Box::new(self.node(x)?))
            }
            Expr::Field { expr, field } => {
                if let Some(name) = self.dotted_name(e) {
                    return self.node(&Expr::Name { sheet: None, name });
                }
                let x = self.node(expr)?;
                self.field_node(x, field)
            }
            Expr::Binary { op, left, right } => {
                let number_to_sheet_ref = *op == BinOp::Range
                    && matches!(left.unwrap_ws(), Expr::Number(_))
                    && matches!(right.unwrap_ws(), Expr::Ref { sheet: Some(_), .. });
                if matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union)
                    && !number_to_sheet_ref
                    && !((meta::is_reference_expr(left)
                        || matches!(left.unwrap_ws(), Expr::Unwritten))
                        && meta::is_reference_expr(right))
                {
                    return Err(CompileError(format!(
                        "the '{}' operator needs references",
                        op.symbol()
                    )));
                }
                Node::Binary(*op, Box::new(self.node(left)?), Box::new(self.node(right)?))
            }
            Expr::Paren(x) => Node::Paren(Box::new(self.node(x)?)),
            Expr::Missing => Node::Missing,
            Expr::Unwritten => Node::Unwritten,
            Expr::Ws {
                before,
                after,
                expr,
            } => Node::Ws {
                before: before.as_str().into(),
                after: after.as_str().into(),
                node: Box::new(self.node(expr)?),
            },
        })
    }

    fn struct_ref(&mut self, table: Option<&str>, spec: &str) -> Result<Node, CompileError> {
        let mut parsed = crate::tspec::parse_spec(spec).map_err(CompileError)?;
        let (tname, columns) = self.cx.sheets.table(table).ok_or_else(|| {
            CompileError(match table {
                Some(t) => format!("'{t}' is not a table"),
                None => "structured reference outside a table".into(),
            })
        })?;

        if parsed.pad != Default::default() {
            if let Some((a, _)) = &parsed.cols {
                let full = format!("{}{}{}", parsed.pad.0, a, parsed.pad.1);
                if columns
                    .iter()
                    .any(|x| xlcalc_core::text::eq_ordinal_ci(x, &full))
                {
                    parsed.cols = Some((full.clone(), full));
                    parsed.pad = Default::default();
                }
            }
        }
        if let Some((a, b)) = &parsed.cols {
            let canon = |c: &str| {
                columns
                    .iter()
                    .find(|x| xlcalc_core::text::eq_ordinal_ci(x, c))
                    .cloned()
                    .ok_or_else(|| CompileError(format!("table '{tname}' has no column '{c}'")))
            };
            parsed.cols = Some((canon(a)?, canon(b)?));

            let (ca, cb) = parsed.cols.as_ref().unwrap();
            if [ca, cb]
                .iter()
                .any(|c| c.chars().any(|ch| ch == '@' || ch < ' '))
            {
                return Err(CompileError(format!(
                    "table '{tname}' column name cannot be referenced"
                )));
            }
        }
        Ok(Node::StructRef {
            table: tname.as_str().into(),
            implicit: table.is_none(),
            spec: parsed,
        })
    }

    fn param_name(&self, e: &Expr) -> Result<Text, CompileError> {
        match e.unwrap_ws() {
            Expr::Name { sheet: None, name } => {
                let n = strip_prefixes(name);

                let ok =
                    relaxed_param_name(n) && (n.len() == name.len() || name.starts_with("_xlpm."));
                if ok && !n.contains('.') {
                    Ok(n.into())
                } else {
                    Err(CompileError(format!(
                        "'{name}' is not a valid parameter name"
                    )))
                }
            }
            Expr::Ref {
                sheet: None,
                kind: RefKind::Cell { row, col },
            } if !row.abs && !col.abs => {
                let n = cell_name(row.index, col.index);
                if r1_style(&n) {
                    return Err(CompileError(format!("'{n}' is not a valid parameter name")));
                }
                Ok(n.as_str().into())
            }
            _ => Err(CompileError("expected a name".into())),
        }
    }

    fn func(&mut self, name: &str, args: &[Expr]) -> Result<Node, CompileError> {
        let mut bare = strip_prefixes(name);

        if bare.len() != name.len() {
            let u = bare.to_uppercase();
            if !(matches!(u.as_str(), "LET" | "LAMBDA" | "SINGLE") || meta::lookup(&u).is_some()) {
                bare = name;
            }
        }

        let up0 = bare.to_uppercase();
        let builtin = matches!(up0.as_str(), "LET" | "LAMBDA") || meta::lookup(&up0).is_some();
        if let Some(slot) = self.local(bare).filter(|_| !builtin) {
            let callee = Box::new(Node::Local {
                slot,
                name: self.scope[slot as usize].clone(),
            });
            return Ok(Node::Call {
                callee,
                args: self.nodes(args)?,
            });
        }
        let up = bare.to_uppercase();
        match up.as_str() {
            "LET" => {
                if args.len() < 3 || args.len().is_multiple_of(2) || args.len() > 254 {
                    return Err(CompileError(
                        "LET needs name/value pairs and a calculation".into(),
                    ));
                }
                let base = self.scope.len() as u32;
                let mut names = Vec::new();
                let mut values = Vec::new();
                for pair in args[..args.len() - 1].chunks(2) {
                    let n = self.param_name(&pair[0])?;
                    if names.iter().any(|q: &Text| q.eq_ignore_ascii_case(&n)) {
                        return Err(CompileError("duplicate LET name".into()));
                    }
                    let mut v = self.node(&pair[1])?;

                    if let Expr::Ws { before, .. } = &pair[0] {
                        if !before.is_empty() {
                            v = Node::Ws {
                                before: format!("\u{3}{before}\u{3}").as_str().into(),
                                after: "".into(),
                                node: Box::new(v),
                            };
                        }
                    }
                    self.scope.push(n.clone());
                    names.push(n);
                    values.push(v);
                }
                let body = self.node(&args[args.len() - 1]);
                self.scope.truncate(base as usize);
                return Ok(Node::Let {
                    names,
                    values,
                    body: Box::new(body?),
                    base,
                });
            }
            "LAMBDA" => {
                if args.is_empty() || args.len() > 254 {
                    return Err(CompileError("LAMBDA needs a calculation".into()));
                }
                let base = self.scope.len() as u32;
                let mut params = Vec::new();
                let mut required = None;
                for p in &args[..args.len() - 1] {
                    let (n, optional) = match p.unwrap_ws() {
                        Expr::StructRef { table: None, spec } => {
                            let inner = spec.trim_matches(|c| c == '[' || c == ']');
                            let e = Expr::Name {
                                sheet: None,
                                name: inner.to_string(),
                            };
                            (self.param_name(&e)?, true)
                        }
                        _ => (self.param_name(p)?, false),
                    };
                    if optional {
                        required.get_or_insert(params.len());
                    } else if required.is_some() {
                        return Err(CompileError(
                            "a required parameter follows an optional one".into(),
                        ));
                    }
                    if params.iter().any(|q: &Text| q.eq_ignore_ascii_case(&n)) {
                        return Err(CompileError("duplicate LAMBDA parameter".into()));
                    }
                    params.push(n);
                }
                let required = required.unwrap_or(params.len());

                if params
                    .iter()
                    .any(|p| xlcalc_core::address::parse_a1_cell(p).is_some())
                    && self
                        .scope
                        .iter()
                        .any(|n| n.eq_ignore_ascii_case("r") || n.eq_ignore_ascii_case("c"))
                {
                    return Err(CompileError("not a valid LAMBDA parameter".into()));
                }
                self.scope.extend(params.iter().cloned());
                let body = if matches!(args[args.len() - 1], Expr::Missing) {
                    Err(CompileError("LAMBDA needs a calculation".into()))
                } else {
                    self.node(&args[args.len() - 1])
                };
                self.scope.truncate(base as usize);
                return Ok(Node::Lambda(Arc::new(LambdaDef {
                    params,
                    required,
                    base,
                    body: body?,
                })));
            }
            _ => {}
        }

        if up == "TABLE" {
            return Err(CompileError("That function isn't valid".into()));
        }
        let stripped_up = strip_prefixes(name).to_uppercase();

        if meta::NAME_ONLY.contains(&&*stripped_up) && !self.cx.sheets.macro_host() {
            if !self.cx.mode.name_context {
                return Err(CompileError("That function isn't valid".into()));
            }

            if args.iter().any(|a| matches!(a, Expr::Ref { .. }))
                || (stripped_up == "GET.CELL" && matches!(args.get(1), Some(Expr::Text(_))))
            {
                return Err(CompileError(
                    "There's an error in the formula you entered.".into(),
                ));
            }
        }
        let macro_host = self.cx.sheets.macro_host();
        if !macro_host
            && (meta::lookup(&stripped_up).is_none()
                || meta::REF_FUNCTIONS.contains(&&*stripped_up))
            && meta::XLM_ONLY.contains(&&*stripped_up)
        {
            return Err(CompileError("That function isn't valid".into()));
        }
        if macro_host && meta::max_args(&stripped_up).is_some_and(|m| args.len() > m) {
            return Err(CompileError(
                "There's an error in the formula you entered.".into(),
            ));
        }

        let block_if = macro_host && up == "IF" && args.len() == 1;
        let shadowed = macro_host && meta::SHADOWING.contains(&&*stripped_up);
        match meta::lookup(&up).filter(|_| !block_if && !shadowed) {
            Some(id) => {
                let def = meta::of(id);

                let count_ok = match crate::legacy_single::ftab(&stripped_up) {
                    Some(f) if up != "IF" => crate::legacy_single::argc_ok(f, args.len()),
                    _ => args.len() >= def.min_args as usize && args.len() <= def.max_args as usize,
                };
                if !count_ok {
                    return Err(CompileError(format!(
                        "{} takes {} argument(s)",
                        def.name,
                        if def.min_args == def.max_args {
                            def.min_args.to_string()
                        } else {
                            format!("{}..{}", def.min_args, def.max_args)
                        }
                    )));
                }
                for (i, a) in args.iter().enumerate() {
                    if def.param_class(i) == meta::ParamClass::Reference
                        && !meta::is_reference_expr(a)
                    {
                        return Err(CompileError(format!(
                            "argument {} of {} must be a reference",
                            i + 1,
                            def.name
                        )));
                    }
                }
                if let Some(check) = def.check {
                    check(args).map_err(|m| CompileError(format!("{}: {m}", def.name)))?;
                }
                if def.volatile() {
                    self.volatile = true;
                }
                let mut nodes = self.nodes(args)?;

                for (i, a) in args.iter().enumerate() {
                    if def.param_class(i) == meta::ParamClass::Reference
                        && matches!(a.unwrap_ws(), Expr::Field { .. })
                    {
                        mark_name_field(&mut nodes[i]);
                    }
                }
                Ok(Node::Func { id, args: nodes })
            }
            None if xlcalc_core::address::parse_a1_cell(bare).is_some() => {
                let (r, c, ra, ca) = xlcalc_core::address::parse_a1_cell(bare).unwrap();
                let callee = self.node(&Expr::Ref {
                    sheet: None,
                    kind: RefKind::Cell {
                        row: xlcalc_parser::ast::Coord { index: r, abs: ra },
                        col: xlcalc_parser::ast::Coord { index: c, abs: ca },
                    },
                })?;
                Ok(Node::Call {
                    callee: Box::new(callee),
                    args: self.nodes(args)?,
                })
            }
            None => {
                let bound = self.cx.sheets.bind_function(&up);

                if let (None, Some((book, _))) = (&bound, bare.rsplit_once('!')) {
                    let known = bare.rsplit_once('!').is_some_and(|(_, f)| {
                        meta::lookup(f).is_some()
                            || meta::XLM_ONLY.contains(&f.to_ascii_uppercase().as_str())
                    });

                    let linked = (known || self.cx.sheets.sheet_id(book).is_none())
                        && self.cx.sheets.ext_book(book);
                    if known && !linked {
                        return Err(CompileError("That function isn't valid".into()));
                    }
                }
                Ok(Node::NamedCall {
                    key: bound.map_or_else(|| up.as_str().into(), |k| k.as_str().into()),

                    display: if self.cx.sheets.bind_function(&up).is_some() {
                        bare.rsplit_once('!').map_or(bare, |(_, f)| f).into()
                    } else {
                        bare.into()
                    },
                    args: self.nodes(args)?,
                })
            }
        }
    }
}

fn mark_name_field(n: &mut Node) {
    crate::deep(|| match n {
        Node::Ws { node, .. } => mark_name_field(node),
        Node::Func { id, args } if meta::of(*id).name == meta::FIELD_FN => {
            args.push(Node::Lit(Value::Bool(true)));
        }
        _ => {}
    })
}

fn cell_name(row: u32, col: u32) -> String {
    format!("{}{}", xlcalc_core::address::col_to_letters(col), row + 1)
}

pub fn name_ch_xls(c: char, first: bool) -> bool {
    if c.is_ascii() {
        c.is_ascii_alphabetic()
            || matches!(c, '_' | '\\')
            || (!first && (c.is_ascii_digit() || matches!(c, '.' | '?')))
    } else if c as u32 > 0xFFFF || c.is_alphabetic() {
        true
    } else {
        !first
            && (xlcalc_parser::digits::national_digit(c).is_some()
                || (!c.is_numeric() && xlcalc_parser::namech::name_char(c, false)))
    }
}

fn relaxed_param_name(n: &str) -> bool {
    let mut chars = n.chars();
    let Some(first) = chars.next() else {
        return false;
    };

    (first.is_ascii_alphabetic()
        || first == '_'
        || first == '\\'
        || (!first.is_ascii() && xlcalc_parser::namech::name_char(first, true)))
        && n.chars().all(|c| {
            c.is_ascii_alphanumeric()
                || matches!(c, '_' | '.' | '\\' | '?')
                || (!c.is_ascii() && xlcalc_parser::namech::name_char(c, false))
        })
        && !n.eq_ignore_ascii_case("TRUE")
        && !n.eq_ignore_ascii_case("FALSE")
        && !r1_style(n)
}

fn r1_style(n: &str) -> bool {
    let up = n.to_ascii_uppercase();
    let limit = |d: &str, max: u64| {
        !d.is_empty()
            && d.chars().all(|c| c.is_ascii_digit())
            && d.trim_start_matches('0')
                .parse::<u64>()
                .is_ok_and(|v| (1..=max).contains(&v))
    };

    if let Some(d) = up.strip_prefix("RC") {
        return limit(d, MAX_COLS as u64);
    }
    if let Some(d) = up.strip_prefix('R') {
        return limit(d, MAX_ROWS as u64);
    }
    up.strip_prefix('C')
        .is_some_and(|d| limit(d, MAX_COLS as u64))
}

pub fn map_node(node: &Node, f: &mut dyn FnMut(&Node) -> Option<Node>) -> Node {
    crate::deep(|| map_node_inner(node, f))
}

fn map_node_inner(node: &Node, f: &mut dyn FnMut(&Node) -> Option<Node>) -> Node {
    if let Some(n) = f(node) {
        return n;
    }
    let mut m = |n: &Node| map_node(n, f);
    match node {
        Node::Unary(op, x) => Node::Unary(*op, Box::new(m(x))),
        Node::Percent(x) => Node::Percent(Box::new(m(x))),
        Node::Spill(x) => Node::Spill(Box::new(m(x))),
        Node::Paren(x) => Node::Paren(Box::new(m(x))),
        Node::MemErr(e, x) => Node::MemErr(*e, Box::new(m(x))),
        Node::Binary(op, a, b) => Node::Binary(*op, Box::new(m(a)), Box::new(m(b))),
        Node::Func { id, args } => Node::Func {
            id: *id,
            args: args.iter().map(&mut m).collect(),
        },
        Node::NamedCall { key, display, args } => Node::NamedCall {
            key: key.clone(),
            display: display.clone(),
            args: args.iter().map(&mut m).collect(),
        },
        Node::Call { callee, args } => Node::Call {
            callee: Box::new(m(callee)),
            args: args.iter().map(&mut m).collect(),
        },
        Node::Let {
            names,
            values,
            body,
            base,
        } => Node::Let {
            names: names.clone(),
            values: values.iter().map(&mut m).collect(),
            body: Box::new(m(body)),
            base: *base,
        },
        Node::Lambda(def) => Node::Lambda(Arc::new(LambdaDef {
            params: def.params.clone(),
            required: def.required,
            base: def.base,
            body: m(&def.body),
        })),
        Node::Ws {
            before,
            after,
            node,
        } => Node::Ws {
            before: before.clone(),
            after: after.clone(),
            node: Box::new(m(node)),
        },
        other => other.clone(),
    }
}

pub fn wrap_mem_errors(root: &Node, errors: &[(usize, XlError)]) -> Node {
    fn rec(node: &Node, seen: &mut usize, errors: &[(usize, XlError)]) -> Node {
        map_node(node, &mut |n| {
            let Node::Binary(op, a, b) = n else {
                return None;
            };
            let a = rec(a, seen, errors);
            let b = rec(b, seen, errors);
            let out = Node::Binary(*op, Box::new(a), Box::new(b));
            if !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union) {
                return Some(out);
            }
            let at = *seen;
            *seen += 1;
            Some(match errors.iter().find(|e| e.0 == at) {
                Some(&(_, error)) => Node::MemErr(error, Box::new(out)),
                None => out,
            })
        })
    }
    rec(root, &mut 0, errors)
}

pub fn walk<'n>(node: &'n Node, f: &mut dyn FnMut(&'n Node)) {
    crate::deep(|| walk_inner(node, f))
}

fn walk_inner<'n>(node: &'n Node, f: &mut dyn FnMut(&'n Node)) {
    f(node);
    match node {
        Node::Unary(_, x)
        | Node::Percent(x)
        | Node::Spill(x)
        | Node::Paren(x)
        | Node::MemErr(_, x) => walk(x, f),
        Node::Ws { node, .. } => walk(node, f),
        Node::Binary(_, a, b) => {
            walk(a, f);
            walk(b, f);
        }
        Node::Func { args, .. } | Node::NamedCall { args, .. } => {
            args.iter().for_each(|a| walk(a, f))
        }
        Node::Call { callee, args } => {
            walk(callee, f);
            args.iter().for_each(|a| walk(a, f));
        }
        Node::Let { values, body, .. } => {
            values.iter().for_each(|v| walk(v, f));
            walk(body, f);
        }
        Node::Lambda(def) => walk(&def.body, f),
        Node::Lit(_)
        | Node::Ref(..)
        | Node::Name { .. }
        | Node::Local { .. }
        | Node::Missing
        | Node::Unwritten
        | Node::Unsupported { .. }
        | Node::DeadRef(_)
        | Node::StructRef { .. } => {}
    }
}

impl Drop for Node {
    fn drop(&mut self) {
        fn take_children(n: &mut Node, todo: &mut Vec<Node>) {
            fn take(todo: &mut Vec<Node>, x: &mut Node) {
                todo.push(std::mem::replace(x, Node::Missing));
            }
            match n {
                Node::Unary(_, x)
                | Node::Percent(x)
                | Node::Spill(x)
                | Node::Paren(x)
                | Node::MemErr(_, x) => take(todo, x),
                Node::Binary(_, a, b) => {
                    take(todo, a);
                    take(todo, b);
                }
                Node::Func { args, .. } | Node::NamedCall { args, .. } => todo.append(args),
                Node::Call { callee, args } => {
                    take(todo, callee);
                    todo.append(args);
                }
                Node::Let { values, body, .. } => {
                    todo.append(values);
                    take(todo, body);
                }
                Node::Ws { node, .. } => take(todo, node),
                _ => {}
            }
        }
        let mut todo: Vec<Node> = Vec::new();
        take_children(self, &mut todo);
        while let Some(mut n) = todo.pop() {
            take_children(&mut n, &mut todo);
        }
    }
}

pub fn remap_sheet(n: &Node, f: &mut dyn FnMut(&SheetRef) -> Option<SheetRef>) -> Option<Node> {
    match n {
        Node::Ref(sr, c) => f(sr).map(|s| Node::Ref(s, *c)),
        Node::Name {
            key,
            display,
            sheet: Some(sr),
        } => f(sr).map(|s| Node::Name {
            key: key.clone(),
            display: display.clone(),
            sheet: Some(s),
        }),
        Node::DeadRef(sr) => f(sr).map(Node::DeadRef),
        _ => None,
    }
}

#[cfg(test)]
mod param_name_tests {
    use super::{r1_style, relaxed_param_name};

    #[test]
    fn r1_style_names_are_the_ones_that_read_as_references() {
        assert!(r1_style("R1") && r1_style("c16384") && r1_style("RC5") && r1_style("R1048576"));
        assert!(!r1_style("RC16385") && !r1_style("RC1048576"));
        assert!(!r1_style("R0") && !r1_style("C0") && !r1_style("C16385") && !r1_style("RC0"));
        assert!(!r1_style("rc") && !r1_style("r1c1") && !r1_style("R1C"));
        assert!(relaxed_param_name("C0") && relaxed_param_name("c"));
        assert!(!relaxed_param_name("R1"));
    }
}

#[cfg(test)]
mod name_ch_xls_tests {
    use super::name_ch_xls;

    #[test]
    fn first_character_rules() {
        assert!(name_ch_xls('a', true) && name_ch_xls('_', true) && name_ch_xls('\\', true));
        assert!(name_ch_xls('é', true));
        assert!(!name_ch_xls('1', true) && !name_ch_xls('.', true) && !name_ch_xls('?', true));
        assert!(name_ch_xls('1', false) && name_ch_xls('.', false) && name_ch_xls('?', false));
        assert!(!name_ch_xls('²', false) && !name_ch_xls(' ', false));
    }
}
