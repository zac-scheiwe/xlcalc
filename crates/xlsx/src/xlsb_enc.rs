use crate::xlsb_ftab::ftab;
use std::collections::HashMap;
use std::sync::OnceLock;
use xlcalc_model::{
    token_classes::FormulaContext, token_classes::TokenClass, token_classes::TokenClasses,
};
use xlcalc_parser::ast::{ArrayItem, BinOp, Coord, Expr, RefKind, SheetSpec, UnaryOp};

const MAX_ROW: u32 = 0xF_FFFF;
const MAX_COL: u32 = 0x3FFF;

#[derive(Clone)]
pub(crate) struct NameEnt {
    pub name: String,
    pub scope: Option<u32>,
    pub flags: u32,
    pub rgce: Vec<u8>,
    pub rgcb: Vec<u8>,
}

pub(crate) struct TableEnt {
    pub id: u32,

    pub names: [String; 2],
    pub columns: Vec<String>,

    pub sheet: u32,

    pub area: Option<TableArea>,
}

#[derive(Clone, Copy)]
pub(crate) struct TableArea {
    pub sheet: u32,
    pub r0: u32,
    pub c0: u32,
    pub r1: u32,
    pub header: bool,
    pub totals: bool,
}

#[derive(Clone, Debug, Default)]
pub(crate) struct ExtBookEnt {
    pub sheets: Vec<String>,
    pub names: Vec<String>,
}

#[derive(Clone, Default)]
pub(crate) struct State {
    pub xti: Vec<(u32, i32, i32)>,
    pub names: Vec<NameEnt>,

    pub ext: Vec<ExtBookEnt>,

    pub legacy: bool,

    pub row: u32,

    pub col: u32,

    pub addins: Vec<String>,

    pub missed: bool,
}

pub(crate) const ADDIN_BOOK: u32 = u32::MAX;

const LAST_LEGACY_FUNC: u16 = 367;

const ADD_IN_FUNCTIONS: &[&str] = &[
    "ACCRINT",
    "ACCRINTM",
    "AMORDEGRC",
    "AMORLINC",
    "BESSELI",
    "BESSELJ",
    "BESSELK",
    "BESSELY",
    "BIN2DEC",
    "BIN2HEX",
    "BIN2OCT",
    "COMPLEX",
    "CONVERT",
    "COUPDAYBS",
    "COUPDAYS",
    "COUPDAYSNC",
    "COUPNCD",
    "COUPNUM",
    "COUPPCD",
    "CUMIPMT",
    "CUMPRINC",
    "DEC2BIN",
    "DEC2HEX",
    "DEC2OCT",
    "DELTA",
    "DISC",
    "DOLLARDE",
    "DOLLARFR",
    "DURATION",
    "EDATE",
    "EFFECT",
    "EOMONTH",
    "ERF",
    "ERFC",
    "FACTDOUBLE",
    "FVSCHEDULE",
    "GCD",
    "GESTEP",
    "HEX2BIN",
    "HEX2DEC",
    "HEX2OCT",
    "IMABS",
    "IMAGINARY",
    "IMARGUMENT",
    "IMCONJUGATE",
    "IMCOS",
    "IMDIV",
    "IMEXP",
    "IMLN",
    "IMLOG10",
    "IMLOG2",
    "IMPOWER",
    "IMPRODUCT",
    "IMREAL",
    "IMSIN",
    "IMSQRT",
    "IMSUB",
    "IMSUM",
    "INTRATE",
    "ISEVEN",
    "ISODD",
    "LCM",
    "MDURATION",
    "MROUND",
    "MULTINOMIAL",
    "NETWORKDAYS",
    "NOMINAL",
    "OCT2BIN",
    "OCT2DEC",
    "OCT2HEX",
    "ODDFPRICE",
    "ODDFYIELD",
    "ODDLPRICE",
    "ODDLYIELD",
    "PRICE",
    "PRICEDISC",
    "PRICEMAT",
    "QUOTIENT",
    "RANDBETWEEN",
    "RECEIVED",
    "SERIESSUM",
    "SQRTPI",
    "TBILLEQ",
    "TBILLPRICE",
    "TBILLYIELD",
    "WEEKNUM",
    "WORKDAY",
    "XIRR",
    "XNPV",
    "YEARFRAC",
    "YIELD",
    "YIELDDISC",
    "YIELDMAT",
    "IMSINH",
    "IMCOSH",
    "IMTAN",
];

impl State {
    fn xti_index(&mut self, first: i32, last: i32) -> u16 {
        self.xti_book(0, first, last)
    }

    fn xti_book(&mut self, book: u32, first: i32, last: i32) -> u16 {
        let key = (book, first, last);
        match self.xti.iter().position(|x| *x == key) {
            Some(i) => i as u16,
            None => {
                self.xti.push(key);
                (self.xti.len() - 1) as u16
            }
        }
    }

    fn future_name(&mut self, name: &str) -> u32 {
        if let Some(i) = self.names.iter().position(|n| n.name == name) {
            return i as u32 + 1;
        }
        self.names.push(NameEnt {
            name: name.to_string(),
            scope: None,
            flags: 0x0002_000B,
            rgce: vec![0x1C, 0x1D],
            rgcb: Vec::new(),
        });
        self.names.len() as u32
    }

    fn param_name(&mut self, name: &str) -> u32 {
        let full = format!("_xlpm.{}", name.strip_prefix("_xlpm.").unwrap_or(name));
        if let Some(i) = self
            .names
            .iter()
            .position(|n| n.name.eq_ignore_ascii_case(&full))
        {
            return i as u32 + 1;
        }
        self.names.push(NameEnt {
            name: full,
            scope: None,
            flags: 0x0002_0019,
            rgce: vec![0x1C, 0x1D],
            rgcb: Vec::new(),
        });
        self.names.len() as u32
    }

    fn find_name(&mut self, name: &str, scope: Option<u32>) -> Option<u32> {
        let found = self
            .names
            .iter()
            .position(|n| n.scope == scope && n.name.eq_ignore_ascii_case(name))
            .map(|i| i as u32 + 1);
        self.missed |= found.is_none();
        found
    }
}

fn bits(c: TokenClass) -> u8 {
    match c {
        TokenClass::Reference => REF,
        TokenClass::Value => 0x40,
        TokenClass::Array => 0x60,
    }
}

const REF: u8 = 0x20;

pub(crate) struct Rgce {
    pub rgce: Vec<u8>,
    pub rgcb: Vec<u8>,
}

impl Rgce {
    pub fn parsed(&self) -> Vec<u8> {
        let mut v = Vec::new();
        v.extend((self.rgce.len() as u32).to_le_bytes());
        v.extend(&self.rgce);
        v.extend((self.rgcb.len() as u32).to_le_bytes());
        v.extend(&self.rgcb);
        v
    }
}

fn func_ids() -> &'static HashMap<&'static str, u16> {
    static IDS: OnceLock<HashMap<&'static str, u16>> = OnceLock::new();
    IDS.get_or_init(|| {
        let mut m = HashMap::new();
        for id in 0..0x400u16 {
            if let Some((name, _)) = ftab(id) {
                m.entry(name).or_insert(id);
            }
        }
        m
    })
}

pub(crate) fn error_code(e: &str) -> Option<u8> {
    Some(match e {
        "#NULL!" => 0x00,
        "#DIV/0!" => 0x07,
        "#VALUE!" => 0x0F,
        "#REF!" => 0x17,
        "#NAME?" => 0x1D,
        "#NUM!" => 0x24,
        "#N/A" => 0x2A,
        "#GETTING_DATA" => 0x2B,
        "#SPILL!" => 0x2D,
        "#CONNECT!" => 0x2E,
        "#BLOCKED!" => 0x2F,
        "#UNKNOWN!" => 0x30,
        "#FIELD!" => 0x31,
        "#CALC!" => 0x32,
        "#BUSY!" => 0x33,
        _ => return None,
    })
}

pub(crate) fn error_byte(text: &str) -> Option<u8> {
    error_code(text)
}

struct Enc<'a> {
    sheets: &'a [String],
    tables: &'a [TableEnt],
    st: &'a mut State,
    cur: Option<u32>,
    out: Vec<u8>,
    ex: Vec<u8>,
    volatile: bool,

    lets: Vec<String>,
    context: FormulaContext,
    classes: TokenClasses,

    in_range: bool,
}

pub(crate) fn encode(
    sheets: &[String],
    tables: &[TableEnt],
    st: &mut State,
    cur: Option<u32>,
    src: &str,
    context: FormulaContext,
) -> Result<Rgce, String> {
    let src = crate::ftext::dead_refs(src, true);
    let expr = xlcalc_parser::parse(&src).map_err(|e| e.to_string())?;
    let mut e = Enc {
        sheets,
        tables,
        st,
        cur,
        out: Vec::new(),
        ex: Vec::new(),
        volatile: false,
        lets: Vec::new(),
        context,
        classes: xlcalc_model::token_classes::token_classes(&expr, context),
        in_range: false,
    };
    e.emit(&expr)?;
    let mut rgce = Vec::new();
    if e.volatile {
        rgce.extend([0x19, 0x01, 0, 0]);
    }
    rgce.extend(e.out);
    Ok(Rgce { rgce, rgcb: e.ex })
}

pub(crate) fn encode_ahead(
    sheets: &[String],
    tables: &[TableEnt],
    st: &State,
    cur: Option<u32>,
    items: &[(usize, u32, u32, &str)],
) -> HashMap<usize, Result<Rgce, String>> {
    use rayon::prelude::*;
    if items.len() < 512 {
        return HashMap::new();
    }
    items
        .par_chunks(1024)
        .flat_map_iter(|chunk| {
            let mut s = st.clone();
            s.missed = false;
            let lens = (s.xti.len(), s.names.len(), s.addins.len());

            let mut last: HashMap<u32, (u32, &str, Rgce)> = HashMap::new();
            chunk
                .iter()
                .filter_map(|&(key, row, col, text)| {
                    (s.row, s.col) = (row, col);
                    if let Some((r0, t0, e0)) = last.get(&col).filter(|_| !s.legacy) {
                        if let Some(moved) = moved(e0, t0, i64::from(row) - i64::from(*r0), text) {
                            #[cfg(debug_assertions)]
                            {
                                let full =
                                    encode(sheets, tables, &mut s, cur, text, FormulaContext::Cell)
                                        .map(|r| (r.rgce, r.rgcb));
                                assert_eq!(
                                    full,
                                    Ok((moved.rgce.clone(), moved.rgcb.clone())),
                                    "{t0} moved to {text}"
                                );
                            }
                            return Some((key, Ok(moved)));
                        }
                    }
                    let r = encode(sheets, tables, &mut s, cur, text, FormulaContext::Cell);
                    if s.missed || (s.xti.len(), s.names.len(), s.addins.len()) != lens {
                        s.xti.truncate(lens.0);
                        s.names.truncate(lens.1);
                        s.addins.truncate(lens.2);
                        s.missed = false;
                        return None;
                    }
                    if let Ok(e) = &r {
                        if movable(e) && !text.contains('[') {
                            let e = Rgce {
                                rgce: e.rgce.clone(),
                                rgcb: Vec::new(),
                            };
                            last.insert(col, (row, text, e));
                        }
                    }
                    Some((key, r))
                })
                .collect::<Vec<_>>()
        })
        .collect()
}

fn ref_walk(rgce: &[u8], mut f: impl FnMut(usize, u8)) -> bool {
    let mut i = 0;
    while let Some(&t) = rgce.get(i) {
        let n = match t {
            0x03..=0x16 => 1,
            0x17 => {
                let Some(cch) = rgce.get(i + 1..i + 3) else {
                    return false;
                };
                3 + 2 * usize::from(u16::from_le_bytes([cch[0], cch[1]]))
            }
            0x19 => match rgce.get(i + 1) {
                Some(0x01 | 0x02 | 0x08 | 0x10 | 0x40 | 0x41) => 4,
                _ => return false,
            },
            0x1C | 0x1D => 2,
            0x1E => 3,
            0x1F => 9,
            0x21 | 0x41 | 0x61 => 3,
            0x22 | 0x42 | 0x62 => 4,
            0x24 | 0x44 | 0x64 => {
                f(i, 0x24);
                7
            }
            0x25 | 0x45 | 0x65 => {
                f(i, 0x25);
                13
            }
            _ => return false,
        };
        i += n;
        if i > rgce.len() {
            return false;
        }
    }
    true
}

fn movable(e: &Rgce) -> bool {
    e.rgcb.is_empty() && ref_walk(&e.rgce, |_, _| {})
}

fn moved(e0: &Rgce, t0: &str, dr: i64, text: &str) -> Option<Rgce> {
    if crate::ftext::shift_formula(t0, dr, 0) != text {
        return None;
    }
    let mut rgce = e0.rgce.clone();
    let mut ok = true;
    let mut row = |rgce: &mut [u8], at: usize, word_at: usize| {
        if u16::from_le_bytes([rgce[word_at], rgce[word_at + 1]]) & 0x8000 == 0 {
            return;
        }
        let r = u32::from_le_bytes([rgce[at], rgce[at + 1], rgce[at + 2], rgce[at + 3]]);
        match u32::try_from(i64::from(r) + dr) {
            Ok(r) if r <= MAX_ROW => rgce[at..at + 4].copy_from_slice(&r.to_le_bytes()),
            _ => ok = false,
        }
    };
    let mut refs = Vec::new();
    ref_walk(&e0.rgce, |i, k| refs.push((i, k)));
    for (i, k) in refs {
        if k == 0x24 {
            row(&mut rgce, i + 1, i + 5);
        } else {
            row(&mut rgce, i + 1, i + 9);
            row(&mut rgce, i + 5, i + 11);
        }
    }
    ok.then_some(Rgce {
        rgce,
        rgcb: Vec::new(),
    })
}

fn word(rel_col: bool, rel_row: bool, col: u32) -> u16 {
    col as u16 | if rel_col { 0x4000 } else { 0 } | if rel_row { 0x8000 } else { 0 }
}

fn cmp_bin(op: BinOp) -> Option<u8> {
    Some(match op {
        BinOp::Add => 0x03,
        BinOp::Sub => 0x04,
        BinOp::Mul => 0x05,
        BinOp::Div => 0x06,
        BinOp::Pow => 0x07,
        BinOp::Concat => 0x08,
        BinOp::Lt => 0x09,
        BinOp::Le => 0x0A,
        BinOp::Eq => 0x0B,
        BinOp::Ge => 0x0C,
        BinOp::Gt => 0x0D,
        BinOp::Ne => 0x0E,
        BinOp::Intersect => 0x0F,
        BinOp::Union => 0x10,
        BinOp::Range => 0x11,
    })
}

impl Enc<'_> {
    fn sheet_index(&self, name: &str) -> Result<i32, String> {
        self.sheets
            .iter()
            .position(|s| s.eq_ignore_ascii_case(name))
            .map(|i| i as i32)
            .ok_or_else(|| format!("unknown sheet {name}"))
    }

    fn ext_book(&self, book: &str) -> Result<(u32, ExtBookEnt), String> {
        let n: usize = book
            .parse()
            .map_err(|_| "reference into another workbook".to_string())?;
        let ent = n
            .checked_sub(1)
            .and_then(|i| self.st.ext.get(i))
            .ok_or("no such linked workbook")?;
        Ok((n as u32, ent.clone()))
    }

    fn ixti(&mut self, spec: &SheetSpec) -> Result<u16, String> {
        match spec {
            SheetSpec::Single(s) if s == "#REF!" => Ok(self.st.xti_index(-1, -1)),
            SheetSpec::Single(s) => {
                let i = self.sheet_index(s)?;
                Ok(self.st.xti_index(i, i))
            }
            SheetSpec::Range(a, b) => {
                let (i, j) = (self.sheet_index(a)?, self.sheet_index(b)?);
                Ok(self.st.xti_index(i.min(j), i.max(j)))
            }
            SheetSpec::External { book, sheet } => {
                let (n, ent) = self.ext_book(book)?;
                match sheet {
                    Some(s) => {
                        let find = |name: &str| {
                            ent.sheets
                                .iter()
                                .position(|x| x.eq_ignore_ascii_case(name))
                                .map(|i| i as i32)
                                .ok_or_else(|| format!("unknown sheet {name} in linked workbook"))
                        };

                        let (i, j) = match s.split_once(':') {
                            Some((a, b)) => (find(a)?, find(b)?),
                            None => {
                                let i = find(s)?;
                                (i, i)
                            }
                        };
                        Ok(self.st.xti_book(n, i.min(j), i.max(j)))
                    }
                    None => Ok(self.st.xti_book(n, -2, -2)),
                }
            }
        }
    }

    fn bits(&self, e: &Expr) -> u8 {
        bits(self.classes.of(e))
    }

    fn sub(&mut self, e: &Expr) -> Result<Vec<u8>, String> {
        let saved = std::mem::take(&mut self.out);
        let r = self.emit(e);
        let got = std::mem::replace(&mut self.out, saved);
        r.map(|()| got)
    }

    fn coord_ref(&mut self, sheet: Option<&SheetSpec>, ptg: u8, cls: u8) -> Result<(), String> {
        match sheet {
            None => self.out.push(ptg | cls),
            Some(s) => {
                let ix = self.ixti(s)?;
                self.out.push((ptg + 0x16) | cls);
                self.out.extend(ix.to_le_bytes());
            }
        }
        Ok(())
    }

    fn emit(&mut self, e: &Expr) -> Result<(), String> {
        match e {
            Expr::Number(n) => {
                if n.fract() == 0.0 && (0.0..=65535.0).contains(n) && !n.is_sign_negative() {
                    self.out.push(0x1E);
                    self.out.extend((*n as u16).to_le_bytes());
                } else {
                    self.out.push(0x1F);
                    self.out.extend(n.to_le_bytes());
                }
            }
            Expr::Text(t) => {
                let units: Vec<u16> = xlcalc_core::text::wide::units(t).collect();
                if units.len() > 255 {
                    return Err("text longer than 255 characters".into());
                }
                self.out.push(0x17);
                self.out.extend((units.len() as u16).to_le_bytes());
                for u in units {
                    self.out.extend(u.to_le_bytes());
                }
            }
            Expr::Bool(b) => self.out.extend([0x1D, u8::from(*b)]),

            Expr::Error(x) if error_code(x.as_str()) == Some(0x17) => {
                self.out.push(0x0A | self.bits(e));
                self.out.extend([0u8; 6]);
            }
            Expr::Error(x) => {
                let c = error_code(x.as_str()).ok_or("error value")?;
                self.out.extend([0x1C, c]);
            }
            Expr::DeadRef(sheet) | Expr::DeadTable { sheet, .. } => {
                let ix = self.ixti(sheet)?;
                self.out.push(0x1C | self.bits(e));
                self.out.extend(ix.to_le_bytes());
                self.out.extend([0u8; 6]);
            }
            Expr::Array(rows) => self.array(rows, self.bits(e))?,
            Expr::Ref { sheet, kind } => self.reference(sheet.as_ref(), kind, self.bits(e))?,
            Expr::Name { sheet, name } => self.name(sheet.as_ref(), name, self.bits(e))?,
            Expr::StructRef { table, spec } => {
                self.struct_ref(table.as_deref(), spec, self.bits(e))?;
            }
            Expr::Func { name, args } => {
                let outer = std::mem::replace(&mut self.in_range, false);
                self.func(name, args, self.bits(e))?;
                self.in_range = outer;
            }
            Expr::Unary { op, expr } => {
                let tok = match op {
                    UnaryOp::Neg => 0x13,
                    UnaryOp::Plus => 0x12,
                    _ => return Err("implicit intersection operator".into()),
                };
                self.emit(expr)?;
                self.out.push(tok);
            }
            Expr::Percent(x) => {
                self.emit(x)?;
                self.out.push(0x14);
            }
            Expr::Binary { op, left, right } => {
                let range = matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union);
                let outermost = range && !self.in_range;
                let at = self.out.len();
                let outer = std::mem::replace(&mut self.in_range, range);
                self.emit(left)?;
                self.emit(right)?;
                self.in_range = outer;
                self.out.push(cmp_bin(*op).ok_or("operator")?);
                if outermost {
                    self.mem(e, at)?;
                }
            }
            Expr::Paren(x) => {
                self.emit(x)?;
                self.out.push(0x15);
            }
            Expr::Missing => self.out.push(0x16),

            Expr::Unwritten => {}
            Expr::Ws { expr, .. } => self.emit(expr)?,
            Expr::Spill(_) => return Err("spill reference operator".into()),
            Expr::Field { .. } => return Err("data type field".into()),
            Expr::Call { callee, args } => {
                let outer = std::mem::replace(&mut self.in_range, false);
                self.emit(callee)?;
                for a in args {
                    self.emit(a)?;
                }
                self.in_range = outer;
                self.out.push(0x02 | self.bits(e));
                self.out.push((args.len() + 1) as u8);
                self.out.extend(0x00FFu16.to_le_bytes());
            }
        }
        Ok(())
    }

    fn mem(&mut self, e: &Expr, at: usize) -> Result<(), String> {
        let class = self.classes.of(e);
        let found = match self.context {
            FormulaContext::Name => Constant::No,
            _ => constant_areas(e),
        };
        let cls = bits(class);
        let mut head = match found {
            Constant::No => vec![0x09 | cls],
            Constant::Error(code) => vec![0x07 | cls, code, 0, 0, 0],
            Constant::Areas(a) if class != TokenClass::Reference && a.len() != 1 => {
                vec![0x07 | cls, 0x0F, 0, 0, 0]
            }
            Constant::Areas(areas) => {
                self.ex.extend((areas.len() as u32).to_le_bytes());
                for v in areas.iter().flatten() {
                    self.ex.extend(v.to_le_bytes());
                }
                vec![0x06 | cls, 0, 0, 0, 0]
            }
        };
        let cce = u16::try_from(self.out.len() - at).map_err(|_| "formula too long")?;
        head.extend(cce.to_le_bytes());
        self.out.splice(at..at, head);
        Ok(())
    }

    fn array(&mut self, rows: &[Vec<ArrayItem>], cls: u8) -> Result<(), String> {
        let h = rows.len();
        let w = rows.first().map_or(0, Vec::len);
        if h == 0 || w == 0 || rows.iter().any(|r| r.len() != w) {
            return Err("ragged array constant".into());
        }
        self.out.push(cls);
        self.out.extend(((w - 1) as u16).to_le_bytes());
        self.out.extend(((h - 1) as u16).to_le_bytes());
        self.out.extend([0u8; 10]);
        self.ex.extend((h as u32).to_le_bytes());
        self.ex.extend((w as u32).to_le_bytes());
        for it in rows.iter().flatten() {
            match it {
                ArrayItem::Number(n) => {
                    self.ex.push(0);
                    self.ex.extend(n.to_le_bytes());
                }
                ArrayItem::Text(t) => {
                    let units: Vec<u16> = xlcalc_core::text::wide::units(t).collect();
                    if units.len() > 255 {
                        return Err("array text longer than 255 characters".into());
                    }
                    self.ex.push(1);
                    self.ex.extend((units.len() as u16).to_le_bytes());
                    for u in units {
                        self.ex.extend(u.to_le_bytes());
                    }
                }
                ArrayItem::Bool(b) => self.ex.extend([2, u8::from(*b)]),
                ArrayItem::Error(x) => {
                    self.ex
                        .extend([4, error_code(x.as_str()).ok_or("error value")?, 0, 0, 0]);
                }
            }
        }
        Ok(())
    }

    fn reference(
        &mut self,
        sheet: Option<&SheetSpec>,
        kind: &RefKind,
        cls: u8,
    ) -> Result<(), String> {
        let rel = |c: &Coord| !c.abs;
        match kind {
            RefKind::Cell { row, col } => {
                self.coord_ref(sheet, 0x04, cls)?;
                self.out.extend(row.index.to_le_bytes());
                self.out
                    .extend(word(rel(col), rel(row), col.index).to_le_bytes());
            }
            RefKind::Area { r0, c0, r1, c1 } => {
                self.coord_ref(sheet, 0x05, cls)?;
                self.out.extend(r0.index.to_le_bytes());
                self.out.extend(r1.index.to_le_bytes());
                self.out
                    .extend(word(rel(c0), rel(r0), c0.index).to_le_bytes());
                self.out
                    .extend(word(rel(c1), rel(r1), c1.index).to_le_bytes());
            }
            RefKind::Cols { c0, c1 } => {
                self.coord_ref(sheet, 0x05, cls)?;
                self.out.extend(0u32.to_le_bytes());
                self.out.extend(MAX_ROW.to_le_bytes());
                self.out
                    .extend(word(rel(c0), false, c0.index).to_le_bytes());
                self.out
                    .extend(word(rel(c1), false, c1.index).to_le_bytes());
            }
            RefKind::Rows { r0, r1 } => {
                self.coord_ref(sheet, 0x05, cls)?;
                self.out.extend(r0.index.to_le_bytes());
                self.out.extend(r1.index.to_le_bytes());
                self.out.extend(word(false, rel(r0), 0).to_le_bytes());
                self.out.extend(word(false, rel(r1), MAX_COL).to_le_bytes());
            }
        }
        Ok(())
    }

    fn name(&mut self, sheet: Option<&SheetSpec>, name: &str, cls: u8) -> Result<(), String> {
        match sheet {
            None if self.lets.iter().any(|l| l.eq_ignore_ascii_case(name)) => {
                let idx = self.st.param_name(name);
                self.out.push(0x03 | cls);
                self.out.extend(idx.to_le_bytes());
            }
            None => {
                let idx = self
                    .cur
                    .and_then(|c| self.st.find_name(name, Some(c)))
                    .or_else(|| self.st.find_name(name, None))
                    .ok_or_else(|| format!("name {name} is not defined"))?;
                self.out.push(0x03 | cls);
                self.out.extend(idx.to_le_bytes());
            }
            Some(SheetSpec::Single(s)) => {
                let i = self.sheet_index(s)?;
                let (idx, ix) = match self.st.find_name(name, Some(i as u32)) {
                    Some(idx) => (idx, self.st.xti_index(i, i)),
                    None => (
                        self.st
                            .find_name(name, None)
                            .ok_or_else(|| format!("name {name} is not defined"))?,
                        self.st.xti_index(-2, -2),
                    ),
                };
                self.out.push(0x19 | cls);
                self.out.extend(ix.to_le_bytes());
                self.out.extend(idx.to_le_bytes());
            }

            Some(SheetSpec::External { book, sheet: None }) if book == "0" => {
                let idx = self
                    .st
                    .find_name(name, None)
                    .ok_or_else(|| format!("name {name} is not defined"))?;
                let ix = self.st.xti_index(-2, -2);
                self.out.push(0x19 | cls);
                self.out.extend(ix.to_le_bytes());
                self.out.extend(idx.to_le_bytes());
            }
            Some(SheetSpec::External { book, sheet: None }) => {
                let (n, ent) = self.ext_book(book)?;
                let idx = ent
                    .names
                    .iter()
                    .position(|x| x.eq_ignore_ascii_case(name))
                    .ok_or_else(|| format!("name {name} is not cached in the linked workbook"))?
                    as u32
                    + 1;
                let ix = self.st.xti_book(n, -2, -2);
                self.out.push(0x19 | cls);
                self.out.extend(ix.to_le_bytes());
                self.out.extend(idx.to_le_bytes());
            }
            Some(_) => return Err("name of another workbook".into()),
        }
        Ok(())
    }

    fn struct_ref(&mut self, table: Option<&str>, spec: &str, cls: u8) -> Result<(), String> {
        let tname = table.ok_or("structured reference without a table name")?;
        let t = self
            .tables
            .iter()
            .find(|t| t.names.iter().any(|n| n.eq_ignore_ascii_case(tname)))
            .ok_or_else(|| format!("unknown table {tname}"))?;
        let col_of = |n: &str| -> Result<u16, String> {
            t.columns
                .iter()
                .position(|c| c.eq_ignore_ascii_case(n))
                .map(|i| i as u16)
                .ok_or_else(|| format!("table {tname} has no column {n}"))
        };
        let mut rows = 0u16;
        let mut cols: Vec<u16> = Vec::new();
        let mut range = false;
        let mut this_row = false;
        for item in split_items(spec) {
            let item = item.trim();
            let (tag, a, rest) = if let Some(tag) = item.strip_prefix('#') {
                (Some(tag.to_string()), String::new(), "")
            } else if let Some(inner) = item.strip_prefix('[') {
                let (a, rest) = bracketed(inner)?;
                match a.strip_prefix('#') {
                    Some(t) => (Some(t.to_string()), String::new(), rest),
                    None => (None, a, rest),
                }
            } else {
                (None, String::new(), "")
            };
            if let Some(tag) = tag {
                match tag.to_ascii_lowercase().as_str() {
                    "all" => rows |= 1,
                    "headers" => rows |= 2,
                    "data" => rows |= 4,
                    "totals" => rows |= 8,
                    "this row" => {
                        rows |= 0x10;
                        this_row = true;
                    }
                    _ => return Err(format!("unknown table item #{tag}")),
                }
            } else if item.starts_with('[') {
                cols.push(col_of(&a)?);
                if let Some(r) = rest.strip_prefix(":[") {
                    let (b, _) = bracketed(r)?;
                    cols.push(col_of(&b)?);
                    range = true;
                }
            } else if !item.is_empty() {
                cols.push(col_of(&unescape_col(item))?);
            }
        }
        let first = cols.first().copied().unwrap_or(0);
        let last = cols.last().copied().unwrap_or(0);
        if self.st.legacy {
            let a = t
                .area
                .ok_or("structured reference without a table location")?;
            let (c0, c1) = if cols.is_empty() {
                (a.c0, a.c0 + t.columns.len().max(1) as u32 - 1)
            } else {
                (
                    a.c0 + u32::from(first.min(last)),
                    a.c0 + u32::from(first.max(last)),
                )
            };
            let hdr = u32::from(a.header);
            let (mut r0, mut r1) = (a.r0 + hdr, a.r1 - u32::from(a.totals));
            if this_row {
                if self.context == FormulaContext::Name || !(r0..=r1).contains(&self.st.row) {
                    self.out.extend([0x1C, 0x17]);
                    return Ok(());
                }
                (r0, r1) = (self.st.row, self.st.row);
            } else if rows & 1 != 0 {
                (r0, r1) = (a.r0, a.r1);
            } else if rows & 2 != 0 && rows & 4 == 0 && rows & 8 == 0 {
                (r0, r1) = (a.r0, a.r0);
            } else if rows & 8 != 0 && rows & 4 == 0 {
                (r0, r1) = (a.r1, a.r1);
            } else if rows & 2 != 0 {
                r0 = a.r0;
            } else if rows & 8 != 0 {
                r1 = a.r1;
            }

            let totals_cell = matches!(self.context, FormulaContext::Cell | FormulaContext::Array)
                && self.tables.iter().any(|t| {
                    t.area.is_some_and(|a| {
                        a.totals
                            && Some(a.sheet) == self.cur
                            && a.r1 == self.st.row
                            && (a.c0..a.c0 + t.columns.len() as u32).contains(&self.st.col)
                    })
                });
            if totals_cell && self.cur == Some(a.sheet) {
                if (r0, c0) == (r1, c1) {
                    self.out.push(0x04 | cls);
                    self.out.extend(r0.to_le_bytes());
                    self.out.extend(word(true, true, c0).to_le_bytes());
                } else {
                    self.out.push(0x05 | cls);
                    self.out.extend(r0.to_le_bytes());
                    self.out.extend(r1.to_le_bytes());
                    self.out.extend(word(true, true, c0).to_le_bytes());
                    self.out.extend(word(true, true, c1).to_le_bytes());
                }
                return Ok(());
            }

            let ix = self.st.xti_index(a.sheet as i32, a.sheet as i32);
            if (r0, c0) == (r1, c1) {
                self.out.push(0x1A | cls);
                self.out.extend(ix.to_le_bytes());
                self.out.extend(r0.to_le_bytes());
                self.out
                    .extend(word(totals_cell, this_row || totals_cell, c0).to_le_bytes());
            } else {
                self.out.push(0x1B | cls);
                self.out.extend(ix.to_le_bytes());
                self.out.extend(r0.to_le_bytes());
                self.out.extend(r1.to_le_bytes());
                self.out
                    .extend(word(totals_cell, this_row || totals_cell, c0).to_le_bytes());
                self.out
                    .extend(word(totals_cell, this_row || totals_cell, c1).to_le_bytes());
            }
            return Ok(());
        }
        let n_cols: u16 = match (cols.len(), range) {
            (0, _) => 0,
            (1, _) => 1,
            _ => 2,
        };

        let mut flags = n_cols | (rows << 2) | u16::from((cls >> 5) - 1) << 10;
        if this_row {
            flags |= 0x0200;
        }
        let sheet = t.sheet as i32;
        let ix = self.st.xti_index(sheet, sheet);
        self.out.extend([0x18, 0x19]);
        self.out.extend(ix.to_le_bytes());
        self.out.extend(flags.to_le_bytes());
        self.out.extend(t.id.to_le_bytes());
        self.out.extend(first.to_le_bytes());
        self.out.extend(last.to_le_bytes());
        Ok(())
    }

    fn legacy_call(&mut self, upper: &str, args: &[Expr], cls: u8) -> Result<(), String> {
        if ADD_IN_FUNCTIONS.contains(&upper) {
            let ix = self.st.xti_book(ADDIN_BOOK, -2, -2);
            let n = match self.st.addins.iter().position(|a| a == upper) {
                Some(i) => i + 1,
                None => {
                    self.st.addins.push(upper.to_string());
                    self.st.addins.len()
                }
            };
            self.out.push(0x19 | REF);
            self.out.extend(ix.to_le_bytes());
            self.out.extend((n as u32).to_le_bytes());
        } else {
            let idx = self.st.future_name(&format!("_xlfn.{upper}"));
            self.out.push(0x03 | REF);
            self.out.extend(idx.to_le_bytes());
        }
        for a in args {
            self.emit(a)?;
        }
        self.call_255(args.len(), cls);
        Ok(())
    }

    fn call_255(&mut self, argc: usize, cls: u8) {
        self.out.push(0x02 | cls);
        self.out.push((argc + 1) as u8);
        self.out.extend(0x00FFu16.to_le_bytes());
    }

    fn let_call(&mut self, args: &[Expr], cls: u8) -> Result<(), String> {
        if args.len() < 3 || args.len().is_multiple_of(2) {
            return Err("LET needs name/value pairs and a result".into());
        }
        let depth = self.lets.len();
        let idx = self.st.future_name("_xlfn.LET");
        self.out.push(0x03 | REF);
        self.out.extend(idx.to_le_bytes());
        for pair in args[..args.len() - 1].chunks(2) {
            let Expr::Name { sheet: None, name } = &pair[0] else {
                return Err("LET variable is not a name".into());
            };
            let ix = self.st.param_name(name);
            self.out.push(0x03 | REF);
            self.out.extend(ix.to_le_bytes());
            self.emit(&pair[1])?;
            self.lets.push(name.clone());
        }
        self.emit(&args[args.len() - 1])?;
        self.lets.truncate(depth);
        self.call_255(args.len(), cls);
        Ok(())
    }

    fn lambda_call(&mut self, args: &[Expr], cls: u8) -> Result<(), String> {
        if args.is_empty() {
            return Err("LAMBDA needs a body".into());
        }
        let depth = self.lets.len();
        let idx = self.st.future_name("_xlfn.LAMBDA");
        self.out.push(0x03 | REF);
        self.out.extend(idx.to_le_bytes());
        for p in &args[..args.len() - 1] {
            let Expr::Name { sheet: None, name } = p else {
                return Err("LAMBDA parameter is not a name".into());
            };
            let ix = self.st.param_name(name);
            self.out.push(0x03 | REF);
            self.out.extend(ix.to_le_bytes());
            self.lets.push(name.clone());
        }
        self.emit(&args[args.len() - 1])?;
        self.lets.truncate(depth);
        self.call_255(args.len(), cls);
        Ok(())
    }

    fn func(&mut self, name: &str, args: &[Expr], cls: u8) -> Result<(), String> {
        let lower = name.to_ascii_lowercase();
        let future = lower.starts_with("_xlfn.") || lower.starts_with("_xlws.");
        let bare = if future { &name[6..] } else { name };
        let upper = bare.to_ascii_uppercase();

        if self.st.legacy && matches!(upper.as_str(), "LAMBDA" | "LET") {
            let (out, ex) = (std::mem::take(&mut self.out), std::mem::take(&mut self.ex));
            let _ = if upper == "LET" {
                self.let_call(args, cls)
            } else {
                self.lambda_call(args, cls)
            };
            (self.out, self.ex) = (out, ex);
            self.st.future_name(&format!("_xlfn.{upper}"));
            return Err(format!("{upper} is not encoded"));
        }
        if upper == "LET" {
            return self.let_call(args, cls);
        }
        if upper == "LAMBDA" {
            return self.lambda_call(args, cls);
        }
        let info = xlcalc_formula::meta::function_info(&upper);
        if info.is_some_and(|f| f.volatile) {
            self.volatile = true;
        }
        if future {
            let inner = upper
                .strip_prefix("_XLWS.")
                .map_or_else(|| upper.clone(), |rest| format!("_xlws.{rest}"));
            let idx = self.st.future_name(&format!("{}{}", &name[..6], inner));
            self.out.push(0x03 | REF);
            self.out.extend(idx.to_le_bytes());
            for a in args {
                self.emit(a)?;
            }
            self.call_255(args.len(), cls);
            return Ok(());
        }

        if self.st.legacy && !func_ids().contains_key(upper.as_str()) {
            if self
                .st
                .names
                .iter()
                .any(|n| n.name.eq_ignore_ascii_case(name))
            {
                return Err(format!("LAMBDA is not encoded (call of the name {name})"));
            }
            self.st.missed = true;
        }
        let Some(&id) = func_ids().get(upper.as_str()) else {
            if info.is_some() {
                return self.legacy_call(&upper, args, cls);
            }
            return Err(format!("function {upper} is not in the function table"));
        };
        if self.st.legacy && id > LAST_LEGACY_FUNC {
            return self.legacy_call(&upper, args, cls);
        }
        let n = args.len();
        match upper.as_str() {
            "IF" if (2..=3).contains(&n) => return self.if_fn(args, cls, id),
            "CHOOSE" if n >= 2 => return self.choose(args, cls, id),
            "IFERROR" if n == 2 => {
                if !self.st.legacy {
                    self.st.future_name("_xlfn.IFERROR");
                }
                self.emit(&args[0])?;
                let f = self.sub(&args[1])?;
                self.out.extend([0x19, 0x80]);
                self.out.extend((f.len() as u16).to_le_bytes());
                self.out.extend(&f);
                self.out.extend([0x19, 0x08]);
                self.out.extend(2u16.to_le_bytes());
                self.out.push(0x01 | cls);
                self.out.extend(id.to_le_bytes());
                return Ok(());
            }
            _ => {}
        }
        for a in args {
            self.emit(a)?;
        }
        let fixed = info.is_some_and(|f| f.min_args == f.max_args && usize::from(f.min_args) == n);
        if upper == "SUM" && n == 1 {
            self.out.extend([0x19, 0x10, 0, 0]);
        } else if fixed {
            self.out.push(0x01 | cls);
            self.out.extend(id.to_le_bytes());
        } else {
            self.out.push(0x02 | cls);
            self.out.push(n as u8);
            self.out.extend(id.to_le_bytes());
        }
        Ok(())
    }

    fn if_fn(&mut self, args: &[Expr], cls: u8, id: u16) -> Result<(), String> {
        self.emit(&args[0])?;
        let t = self.sub(&args[1])?;
        self.out.extend([0x19, 0x02]);
        self.out.extend((t.len() as u16 + 4).to_le_bytes());
        self.out.extend(&t);
        if args.len() == 3 {
            let f = self.sub(&args[2])?;
            self.out.extend([0x19, 0x08]);
            self.out.extend((f.len() as u16 + 7).to_le_bytes());
            self.out.extend(&f);
        }
        self.out.extend([0x19, 0x08]);
        self.out.extend(3u16.to_le_bytes());
        self.out.push(0x02 | cls);
        self.out.push(args.len() as u8);
        self.out.extend(id.to_le_bytes());
        Ok(())
    }

    fn choose(&mut self, args: &[Expr], cls: u8, id: u16) -> Result<(), String> {
        self.emit(&args[0])?;
        let picks: Vec<Vec<u8>> = args[1..]
            .iter()
            .map(|a| self.sub(a))
            .collect::<Result<_, _>>()?;
        let n = picks.len();
        self.out.extend([0x19, 0x04]);
        self.out.extend((n as u16).to_le_bytes());
        let mut at = (n as u16 + 1) * 2;
        for p in &picks {
            self.out.extend(at.to_le_bytes());
            at += p.len() as u16 + 4;
        }
        self.out.extend(at.to_le_bytes());
        let mut after: usize = picks.iter().map(|p| p.len() + 4).sum::<usize>() + 4;
        for p in &picks {
            after -= p.len() + 4;
            self.out.extend(p);
            self.out.extend([0x19, 0x08]);
            self.out.extend(((after - 1) as u16).to_le_bytes());
        }
        self.out.push(0x02 | cls);
        self.out.push((n + 1) as u8);
        self.out.extend(id.to_le_bytes());
        Ok(())
    }
}

enum Constant {
    No,
    Error(u8),

    Areas(Vec<[u32; 4]>),
}

fn constant_areas(e: &Expr) -> Constant {
    match e {
        Expr::Paren(x) | Expr::Ws { expr: x, .. } => constant_areas(x),
        Expr::Ref { sheet: None, kind } => {
            let (a, b) = match kind {
                RefKind::Cell { row, col } => ((row.index, row.index), (col.index, col.index)),
                RefKind::Area { r0, c0, r1, c1 } => ((r0.index, r1.index), (c0.index, c1.index)),
                RefKind::Cols { c0, c1 } => ((0, MAX_ROW), (c0.index, c1.index)),
                RefKind::Rows { r0, r1 } => ((r0.index, r1.index), (0, MAX_COL)),
            };
            Constant::Areas(vec![[a.0, a.1, b.0, b.1]])
        }
        Expr::Error(x) => error_code(x.as_str()).map_or(Constant::No, Constant::Error),
        Expr::DeadRef(_) => Constant::Error(0x17),
        Expr::Binary { op, left, right } => {
            let (mut l, r) = match (constant_areas(left), constant_areas(right)) {
                (Constant::No, _) | (_, Constant::No) => return Constant::No,
                (Constant::Error(c), _) | (_, Constant::Error(c)) => return Constant::Error(c),
                (Constant::Areas(l), Constant::Areas(r)) => (l, r),
            };
            match op {
                BinOp::Union => {
                    l.extend(r);
                    Constant::Areas(l)
                }
                BinOp::Intersect => {
                    let both: Vec<[u32; 4]> = l
                        .iter()
                        .flat_map(|a| r.iter().map(move |b| (a, b)))
                        .map(|(a, b)| {
                            [
                                a[0].max(b[0]),
                                a[1].min(b[1]),
                                a[2].max(b[2]),
                                a[3].min(b[3]),
                            ]
                        })
                        .filter(|v| v[0] <= v[1] && v[2] <= v[3])
                        .collect();
                    if both.is_empty() {
                        Constant::Error(0x00)
                    } else {
                        Constant::Areas(both)
                    }
                }
                BinOp::Range => {
                    let all = l.iter().chain(&r);
                    let bound = all.fold([u32::MAX, 0, u32::MAX, 0], |m, a| {
                        [
                            m[0].min(a[0]),
                            m[1].max(a[1]),
                            m[2].min(a[2]),
                            m[3].max(a[3]),
                        ]
                    });
                    Constant::Areas(vec![bound])
                }
                _ => Constant::No,
            }
        }
        _ => Constant::No,
    }
}

fn split_items(spec: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut cur = String::new();
    let mut depth = 0;
    let mut chars = spec.chars();
    while let Some(c) = chars.next() {
        match c {
            '\'' => {
                cur.push(c);
                if let Some(n) = chars.next() {
                    cur.push(n);
                }
            }
            '[' => {
                depth += 1;
                cur.push(c);
            }
            ']' => {
                depth -= 1;
                cur.push(c);
            }
            ',' if depth == 0 => out.push(std::mem::take(&mut cur)),
            _ => cur.push(c),
        }
    }
    if !cur.trim().is_empty() {
        out.push(cur);
    }
    out
}

fn bracketed(s: &str) -> Result<(String, &str), String> {
    let mut name = String::new();
    let mut it = s.char_indices();
    while let Some((i, c)) = it.next() {
        match c {
            '\'' => {
                if let Some((_, n)) = it.next() {
                    name.push(n);
                }
            }
            ']' => return Ok((name, &s[i + 1..])),
            _ => name.push(c),
        }
    }
    Err("unbalanced table item".into())
}

fn unescape_col(s: &str) -> String {
    let mut o = String::new();
    let mut it = s.chars();
    while let Some(c) = it.next() {
        if c == '\'' {
            if let Some(n) = it.next() {
                o.push(n);
            }
        } else {
            o.push(c);
        }
    }
    o
}

#[cfg(test)]
mod tests {
    use super::*;

    fn hex(b: &[u8]) -> String {
        b.iter().map(|x| format!("{x:02x}")).collect()
    }

    fn enc(src: &str) -> String {
        let sheets = vec![
            "Sheet1".to_string(),
            "Sheet2".to_string(),
            "My Sheet".to_string(),
        ];
        let tables = [TableEnt {
            id: 1,
            names: ["Tbl".into(), "Tbl".into()],
            columns: vec!["col".into(), "col2".into()],
            sheet: 0,
            area: None,
        }];
        let mut st = State::default();
        let r = encode(
            &sheets,
            &tables,
            &mut st,
            Some(0),
            src,
            FormulaContext::Cell,
        )
        .unwrap();
        hex(&r.rgce)
    }

    #[test]
    fn moved_encodings_match_the_encoder() {
        let sheets = vec!["Sheet1".to_string(), "Sheet2".to_string()];
        let shapes = [
            "A{r}*2",
            "B{r}+C{r}",
            "SUM(A{r}:C{r})*$B$1",
            "IF(A{r}>1,\"x{r}\",B{r})",
            "A$1+$A{r}-A{q}",
            "COUNT(B:B)+A{r}",
            "ROW({r}:{r})+A{r}",
            "SUM(A{r}:A{q})",
            "-A{r}%^2&\"a\"",
            "RAND()+A{r}",
            "A1+1",
            "Sheet2!A{r}",
            "SUM(A{r},B{r}:C{q})",
        ];
        let mut moves = 0;
        for shape in shapes {
            let at = |r: u32| {
                shape
                    .replace("{r}", &(r + 1).to_string())
                    .replace("{q}", &(r + 4).to_string())
            };
            let mut st = State::default();
            let rows = [0u32, 1, 2, 5, 6, 1_048_570, 1_048_571];
            let mut last: Option<(u32, String, Rgce)> = None;
            for &r in &rows {
                let text = at(r);
                let full =
                    encode(&sheets, &[], &mut st, Some(0), &text, FormulaContext::Cell).unwrap();
                if let Some((r0, t0, e0)) = &last {
                    if let Some(m) = moved(e0, t0, i64::from(r) - i64::from(*r0), &text) {
                        assert_eq!((&m.rgce, &m.rgcb), (&full.rgce, &full.rgcb), "{text}");
                        moves += 1;
                    }
                }
                if movable(&full) {
                    last = Some((r, text, full));
                }
            }
        }

        assert!(moves >= 30, "{moves}");
    }

    #[test]
    fn encoding_ahead_matches_encoding_in_order() {
        let sheets = vec!["Sheet1".to_string(), "Sheet2".to_string()];
        let tables = [TableEnt {
            id: 1,
            names: ["Tbl".into(), "Tbl".into()],
            columns: vec!["col".into(), "col2".into()],
            sheet: 0,
            area: None,
        }];
        let shapes = [
            "A{r}*2",
            "B{r}+C{r}",
            "SUM(Sheet2!A{r}:B{r})",
            "XLOOKUP(A{r},B:B,C:C)",
            "LET(x,A{r},x+1)",
            "EDATE(A{r},1)",
            "Total+A{r}",
            "Missing{r}",
            "Sheet2!A{r}+Sheet1!B{r}",
            "SEQUENCE({r})",
            "Tbl[col]",
            "1+",
        ];
        for legacy in [false, true] {
            let base = || {
                let mut st = State {
                    legacy,
                    ..State::default()
                };
                st.names.push(NameEnt {
                    name: "Total".into(),
                    scope: None,
                    flags: 0,
                    rgce: vec![0x1C, 0x1D],
                    rgcb: Vec::new(),
                });
                st
            };
            let texts: Vec<(u32, u32, String)> = (0..3000u32)
                .map(|i| {
                    let k = ((i * 7919) % 97) as usize % shapes.len();
                    let s = if i % 5 == 0 {
                        shapes[k]
                    } else {
                        shapes[i as usize % 2]
                    };
                    (i, i % 3, s.replace("{r}", &(i % 900 + 1).to_string()))
                })
                .collect();
            let items: Vec<(usize, u32, u32, &str)> = texts
                .iter()
                .enumerate()
                .map(|(k, (r, c, t))| (k, *r, *c, t.as_str()))
                .collect();
            let mut seq = base();
            let mut mixed = base();
            let ahead = encode_ahead(&sheets, &tables, &mixed, Some(0), &items);
            assert!(ahead.len() > 2000, "{} of 3000 ahead", ahead.len());
            let mut ahead = ahead;
            for &(k, row, col, text) in &items {
                (seq.row, seq.col) = (row, col);
                let want = encode(
                    &sheets,
                    &tables,
                    &mut seq,
                    Some(0),
                    text,
                    FormulaContext::Cell,
                );
                let got = match ahead.remove(&k) {
                    Some(r) => r,
                    None => {
                        (mixed.row, mixed.col) = (row, col);
                        encode(
                            &sheets,
                            &tables,
                            &mut mixed,
                            Some(0),
                            text,
                            FormulaContext::Cell,
                        )
                    }
                };
                let key = |r: &Result<Rgce, String>| match r {
                    Ok(x) => (hex(&x.rgce), hex(&x.rgcb)),
                    Err(e) => (e.clone(), String::new()),
                };
                assert_eq!(key(&got), key(&want), "{text} legacy {legacy}");
            }
            assert_eq!(seq.xti, mixed.xti);
            assert_eq!(seq.addins, mixed.addins);
            let names = |s: &State| s.names.iter().map(|n| n.name.clone()).collect::<Vec<_>>();
            assert_eq!(names(&seq), names(&mixed));
        }
    }

    #[test]
    fn operators_and_literals() {
        assert_eq!(enc("1+2*3"), "1e01001e02001e03000503");
        assert_eq!(enc("-A5"), "440400000000c013");
        assert_eq!(enc("A5%"), "440400000000c014");
        assert_eq!(enc("TRUE"), "1d01");
        assert_eq!(enc("#N/A"), "1c2a");
        assert_eq!(enc("1.5"), "1f000000000000f83f");
        assert_eq!(enc("65535"), "1effff");
        assert_eq!(enc("65536"), "1f000000000000f040");
        assert_eq!(enc("\"a\"\"b\""), "170300610022006200");
        assert_eq!(enc("A1<>B1"), "440000000000c0440000000001c00e");
        assert_eq!(enc("A$1+$A1"), "440000000000404400000000008003");
    }

    #[test]
    fn references() {
        assert_eq!(enc("$A$1"), "44000000000000");
        assert_eq!(enc("Sheet2!A1"), "5a00000000000000c0");
        assert_eq!(enc("Sheet1!A1"), "5a00000000000000c0");
        assert_eq!(
            enc("Sheet1!A1+Sheet2!A1"),
            "5a00000000000000c05a01000000000000c003"
        );
        assert_eq!(enc("A:A"), "4500000000ffff0f0000400040");
        assert_eq!(enc("1:3"), "4500000000020000000080ffbf");
        assert_eq!(enc("$A:$B"), "4500000000ffff0f0000000100");
    }

    #[test]
    fn functions() {
        assert_eq!(enc("SUM(A1:A5)"), "25000000000400000000c000c019100000");
        assert_eq!(enc("SUM(A1,B1)"), "240000000000c0240000000001c042020400");
        assert_eq!(enc("SUM(1,2)"), "1e01001e020042020400");
        assert_eq!(
            enc("IF(A1,1,2)"),
            "440000000000c0190207001e010019080a001e02001908030042030100"
        );
        assert_eq!(
            enc("IF(A1,1)"),
            "440000000000c0190207001e01001908030042020100"
        );
        assert_eq!(
            enc("IF(A1,1,)"),
            "440000000000c0190207001e010019080800161908030042030100"
        );
        assert_eq!(
            enc("CHOOSE(2,1,2,3)"),
            "1e02001904030008000f0016001d001e0100190811001e020019080a001e03001908030042046400"
        );
        assert_eq!(enc("NOW()"), "19010000414a00");
        assert_eq!(enc("ROW()"), "42000800");
        assert_eq!(enc("ABS(A1)"), "440000000000c0411800");
        assert_eq!(
            enc("IFERROR(A1,0)"),
            "440000000000c0198003001e00001908020041e001"
        );
        assert_eq!(
            enc("VLOOKUP(A1,B1:C5,2,FALSE)"),
            "440000000000c025000000000400000001c002c01e02001d0042046600"
        );
    }

    #[test]
    fn arrays_and_tables() {
        let sheets = vec!["Sheet1".to_string()];
        let mut st = State::default();
        let r = encode(
            &sheets,
            &[],
            &mut st,
            None,
            "{\"a\",TRUE}",
            FormulaContext::Cell,
        )
        .unwrap();
        assert_eq!(
            hex(&r.rgce),
            "40010000000000000000000000000000".get(..30).unwrap()
        );
        assert_eq!(hex(&r.rgcb), "010000000200000001010061000201");
        assert_eq!(enc("Tbl[col]"), "1819000001040100000000000000");
        assert_eq!(
            enc("Tbl[[#This Row],[col]]"),
            "1819000041060100000000000000"
        );
        assert_eq!(enc("Tbl[[col]:[col2]]"), "1819000002040100000000000100");
        assert_eq!(enc("Tbl[#All]"), "1819000004040100000000000000");
    }

    #[test]
    fn operand_classes_and_memory_tokens() {
        assert_eq!(enc("EDATE(A1,1)"), "240000000000c01e010041c101");
        assert_eq!(enc("ERF(A1)"), "240000000000c04201a701");
        assert_eq!(enc("REPT(A1,A2)"), "440000000000c0440100000000c0411e00");

        assert_eq!(
            enc("SUM((A1,A2))"),
            "26000000000f00240000000000c0240100000000c0101519100000"
        );
        assert_eq!(
            enc("SUM((A1,#REF!))"),
            "27170000000f00240000000000c02a000000000000101519100000"
        );
        let sheets = vec!["Sheet1".to_string()];
        let mut st = State::default();
        let r = encode(
            &sheets,
            &[],
            &mut st,
            Some(0),
            "SUM(A2:A4*{1;10;100})",
            FormulaContext::Array,
        )
        .unwrap();
        assert_eq!(
            hex(&r.rgce),
            "65010000000300000000c000c06000000200000000000000000000000519100000"
        );
    }

    #[test]
    fn future_functions_use_a_hidden_name() {
        let sheets = vec!["Sheet1".to_string()];
        let mut st = State::default();
        let r = encode(
            &sheets,
            &[],
            &mut st,
            None,
            "_xlfn.SEQUENCE(3)",
            FormulaContext::Cell,
        )
        .unwrap();
        assert_eq!(hex(&r.rgce), "23010000001e03004202ff00");
        assert_eq!(st.names[0].name, "_xlfn.SEQUENCE");
    }

    #[test]
    fn undefined_names_are_errors() {
        let sheets = vec!["Sheet1".to_string()];
        let mut st = State::default();
        assert!(encode(&sheets, &[], &mut st, None, "nope+1", FormulaContext::Cell).is_err());
    }
}
