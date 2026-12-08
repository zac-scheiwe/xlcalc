use crate::calc_fast::{arith, cv_num, is_cmp, num_value, numr, read_any, read_at, Num};
use std::sync::{Arc, Weak};
use xlcalc_core::address::{CellAddr, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::Value;
use xlcalc_formula::formula::{CRef, Formula, Node, Rc, SheetRef};
use xlcalc_formula::meta::FuncId;
use xlcalc_model::workbook::{Entry, FormulaId};
use xlcalc_parser::ast::BinOp;

const CODE: usize = 16;
const LITS: usize = 2;
const REFS: usize = 2;

const STACK: usize = 6;

const END: u8 = 0;

const LIT: u8 = 1;

const REF: u8 = 2;
const TODAY: u8 = 3;
const NOW: u8 = 4;
const RAND: u8 = 5;

const OFS: u8 = 11;

const ARITH: u8 = 6;

const SNAP: u8 = 7;

const CMP: u8 = 8;

const JF: u8 = 9;

const JMP: u8 = 10;

const ARITH_OPS: [BinOp; 5] = [BinOp::Add, BinOp::Sub, BinOp::Mul, BinOp::Div, BinOp::Pow];
const CMP_OPS: [BinOp; 6] = [
    BinOp::Eq,
    BinOp::Ne,
    BinOp::Lt,
    BinOp::Le,
    BinOp::Gt,
    BinOp::Ge,
];

pub(crate) struct Kernel {
    formula: Weak<Formula>,
    code: [u8; CODE],
    lits: [f64; LITS],

    refs: [(Rc, Rc, u32); REFS],
}

const OWN: u32 = u32::MAX;

impl Default for Kernel {
    fn default() -> Self {
        Self {
            formula: Weak::new(),
            code: [END; CODE],
            lits: [0.0; LITS],
            refs: [(Rc { v: 0, abs: false }, Rc { v: 0, abs: false }, OWN); REFS],
        }
    }
}

struct Ids {
    if_: FuncId,
    offset: FuncId,
    today: FuncId,
    now: FuncId,
    rand: FuncId,
}

fn ids() -> &'static Ids {
    static IDS: std::sync::OnceLock<Ids> = std::sync::OnceLock::new();
    IDS.get_or_init(|| {
        let id = |n: &str| xlcalc_formula::meta::lookup(n).unwrap_or(FuncId::MAX);
        Ids {
            if_: id("IF"),
            offset: id("OFFSET"),
            today: id("TODAY"),
            now: id("NOW"),
            rand: id("RAND"),
        }
    })
}

fn strip(n: &Node) -> &Node {
    match n {
        Node::Ws { node, .. } | Node::Paren(node) => strip(node),
        n => n,
    }
}

fn names_nothing(n: &Node) -> bool {
    match n {
        Node::Ws { node, .. } | Node::Paren(node) => names_nothing(node),
        Node::Lit(_) => true,
        Node::Binary(_, a, b) => names_nothing(a) && names_nothing(b),
        Node::Func { args, .. } => args.iter().all(names_nothing),
        _ => false,
    }
}

struct Asm {
    k: Kernel,
    len: usize,
    lits: usize,
    refs: usize,

    depth: usize,
}

impl Asm {
    fn op(&mut self, op: u8) -> Option<()> {
        if self.len + 1 >= CODE {
            return None;
        }
        self.k.code[self.len] = op;
        self.len += 1;
        Some(())
    }

    fn op2(&mut self, op: u8, arg: u8) -> Option<()> {
        self.op(op)?;
        self.op(arg)
    }

    fn push(&mut self) -> Option<()> {
        self.depth += 1;
        (self.depth <= STACK).then_some(())
    }

    fn cell(&mut self, sheet: &SheetRef, row: Rc, col: Rc, offset: bool) -> Option<u8> {
        let sheet = match sheet {
            SheetRef::Current | SheetRef::Own => OWN,

            SheetRef::Sheet(id) if offset && id.0 >= xlcalc_formula::formula::EXT_BASE => {
                return None
            }
            SheetRef::Sheet(id) if id.0 != OWN => id.0,
            _ => return None,
        };
        let i = self.refs;
        if i >= REFS {
            return None;
        }
        self.k.refs[i] = (row, col, sheet);
        self.refs += 1;
        Some(i as u8)
    }

    fn offset(&mut self, args: &[Node]) -> Option<()> {
        let [base, dr, dc] = args else { return None };
        let Node::Ref(sheet, CRef::Cell { row, col }) = strip(base) else {
            return None;
        };

        fn whole(n: &Node) -> Option<i64> {
            match strip(n) {
                Node::Lit(Value::Number(x)) if x.fract() == 0.0 && x.abs() < 1e7 => Some(*x as i64),
                Node::Unary(xlcalc_parser::ast::UnaryOp::Neg, x) => whole(x).map(|v| -v),
                _ => None,
            }
        }
        let dr = i8::try_from(whole(dr)?).ok()?;
        let dc = i8::try_from(whole(dc)?).ok()?;
        let i = self.cell(sheet, *row, *col, true)?;
        self.op2(OFS, i)?;
        self.op2(dr as u8, dc as u8)?;
        self.push()
    }

    fn num(&mut self, n: &Node) -> Option<()> {
        let k = ids();
        match n {
            Node::Ws { node, .. } | Node::Paren(node) => self.num(node),
            Node::Lit(Value::Number(x)) => {
                let i = self.lits;
                if i >= LITS {
                    return None;
                }
                self.k.lits[i] = *x;
                self.lits += 1;
                self.op2(LIT, i as u8)?;
                self.push()
            }
            Node::Ref(sheet, CRef::Cell { row, col }) => {
                let i = self.cell(sheet, *row, *col, false)?;
                self.op2(REF, i)?;
                self.push()
            }
            Node::Binary(op, a, b) => {
                let o = ARITH_OPS.iter().position(|x| x == op)?;
                self.num(a)?;
                self.num(b)?;
                self.op2(ARITH, o as u8)?;
                self.depth -= 1;
                Some(())
            }
            Node::Func { id, args } if args.is_empty() => {
                let op = if *id == k.today {
                    TODAY
                } else if *id == k.now {
                    NOW
                } else if *id == k.rand {
                    RAND
                } else {
                    return None;
                };
                self.op(op)?;
                self.push()
            }
            Node::Func { id, args } if *id == k.offset => self.offset(args),
            Node::Func { id, args } if *id == k.if_ => {
                let [c, t, f] = args.as_slice() else {
                    return None;
                };
                self.pick(c, t, f)
            }
            _ => None,
        }
    }

    fn pick(&mut self, c: &Node, t: &Node, f: &Node) -> Option<()> {
        if !names_nothing(t) || !names_nothing(f) {
            return None;
        }
        self.cond(c)?;
        self.op2(JF, 0)?;
        self.depth -= 1;
        let jf = self.len - 1;
        let base = self.depth;
        self.num(t)?;
        self.op2(JMP, 0)?;
        let jmp = self.len - 1;
        self.k.code[jf] = self.len as u8;
        self.depth = base;
        self.num(f)?;
        self.k.code[jmp] = self.len as u8;
        Some(())
    }

    fn cond(&mut self, c: &Node) -> Option<()> {
        let Node::Binary(op, a, b) = strip(c) else {
            return None;
        };
        if !is_cmp(*op) {
            return None;
        }
        let o = CMP_OPS.iter().position(|x| x == op)?;
        self.num(a)?;
        self.num(b)?;
        self.op2(CMP, o as u8)?;
        self.depth -= 1;
        Some(())
    }

    fn root(&mut self, root: &Node) -> Option<()> {
        match root.unwrap_ws() {
            Node::Binary(op @ (BinOp::Add | BinOp::Sub), a, b) => {
                self.num(a)?;
                self.num(b)?;
                self.op2(SNAP, (*op == BinOp::Sub) as u8)
            }
            r => match strip(r) {
                Node::Binary(op, ..) if is_cmp(*op) => self.cond(r),
                _ => self.num(r),
            },
        }
    }
}

pub(crate) fn compile(formula: &Arc<Formula>) -> Kernel {
    let mut asm = Asm {
        k: Kernel::default(),
        len: 0,
        lits: 0,
        refs: 0,
        depth: 0,
    };
    let mut k = match asm.root(&formula.root) {
        Some(()) => asm.k,
        None => Kernel::default(),
    };
    k.formula = Arc::downgrade(formula);
    k
}

impl Kernel {
    #[inline]
    pub(crate) fn is_of(&self, formula: &Arc<Formula>) -> bool {
        std::ptr::eq(self.formula.as_ptr(), Arc::as_ptr(formula))
    }

    #[inline]
    pub(crate) fn answers(&self) -> bool {
        self.code[0] != END
    }

    pub(crate) fn run(
        &self,
        wb: crate::host::BookRef<'_>,
        top: FormulaId,
        host: CellAddr,
        draw: Option<u64>,
    ) -> Option<(Value, u32)> {
        #[derive(Clone, Copy)]
        enum Slot {
            N(Num),
            B(bool),
        }
        let mut stack = [Slot::B(false); STACK];
        let mut sp = 0usize;
        let (mut refs, mut clock, mut used) = (false, false, 0u32);
        let mut out = None;
        let mut ip = 0usize;
        macro_rules! pop_num {
            () => {{
                sp -= 1;
                match stack[sp] {
                    Slot::N(x) => x,
                    Slot::B(_) => return None,
                }
            }};
        }
        loop {
            let op = self.code[ip];
            let arg = self.code.get(ip + 1).copied().unwrap_or(0) as usize;
            ip += 1;
            let push = match op {
                END => break,
                LIT => {
                    ip += 1;
                    Slot::N(Ok(self.lits[arg]))
                }
                REF => {
                    ip += 1;
                    refs = true;
                    let (row, col, sheet) = self.refs[arg];
                    let cell = CRef::Cell { row, col };
                    let sheet = match sheet {
                        OWN => SheetRef::Own,
                        s => SheetRef::Sheet(SheetId(s)),
                    };
                    Slot::N(cv_num(read_any(wb, top, host, &sheet, &cell)?)?)
                }
                OFS => {
                    let (dr, dc) = (self.code[ip + 1] as i8, self.code[ip + 2] as i8);
                    ip += 3;
                    refs = true;
                    let (row, col, sheet) = self.refs[arg];
                    let sid = match sheet {
                        OWN => host.sheet,
                        s => SheetId(s),
                    };
                    let br = row.resolve(host.row, MAX_ROWS, false)?;
                    let bc = col.resolve(host.col, MAX_COLS, false)?;

                    let sh = wb.model.sheet(sid)?;
                    match sh.cells.get(br, bc) {
                        Some(Entry::Formula(g)) if wb.model.hot(*g).dirty => return None,
                        None if sh.spills.owner_of(br, bc).is_some() => return None,
                        _ => {}
                    }
                    let r = br as i64 + dr as i64;
                    let c = bc as i64 + dc as i64;
                    if !(0..MAX_ROWS as i64).contains(&r) || !(0..MAX_COLS as i64).contains(&c) {
                        return None;
                    }
                    Slot::N(cv_num(read_at(wb, top, sid, r as u32, c as u32)?)?)
                }
                TODAY => {
                    clock = true;
                    Slot::N(Ok(wb.calc.state.now().floor()))
                }
                NOW => {
                    clock = true;
                    Slot::N(Ok(wb.calc.state.now()))
                }
                RAND => {
                    let base = draw?;
                    used += 1;
                    clock = true;
                    Slot::N(Ok(crate::workbook::splitmix(
                        base.wrapping_add(crate::volpre::GAMMA.wrapping_mul(used as u64)),
                    )))
                }
                ARITH => {
                    ip += 1;
                    let y = pop_num!();
                    let x = pop_num!();
                    Slot::N(numr(arith(ARITH_OPS[arg], x, y, false))?)
                }
                SNAP => {
                    let y = pop_num!();
                    let x = pop_num!();
                    out = Some(arith(ARITH_OPS[arg], x, y, true));
                    break;
                }
                CMP => {
                    ip += 1;
                    let (Ok(y), Ok(x)) = (pop_num!(), pop_num!()) else {
                        return None;
                    };
                    let ord = xlcalc_core::number::cmp_numbers(x, y);
                    use std::cmp::Ordering::*;
                    Slot::B(match CMP_OPS[arg] {
                        BinOp::Eq => ord == Equal,
                        BinOp::Ne => ord != Equal,
                        BinOp::Lt => ord == Less,
                        BinOp::Le => ord != Greater,
                        BinOp::Gt => ord == Greater,
                        _ => ord != Less,
                    })
                }
                JF => {
                    sp -= 1;
                    let Slot::B(b) = stack[sp] else {
                        return None;
                    };
                    ip = if b { ip + 1 } else { arg };
                    continue;
                }
                JMP => {
                    ip = arg;
                    continue;
                }
                _ => return None,
            };
            stack[sp] = push;
            sp += 1;
        }
        let v = match out {
            Some(v) => v,
            None => match stack[..sp] {
                [Slot::N(x)] => num_value(x),
                [Slot::B(b)] => Value::Bool(b),
                _ => return None,
            },
        };
        (refs || clock).then_some((v, used))
    }
}
