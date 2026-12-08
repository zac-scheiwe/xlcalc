use crate::datatable::DataTable;
use crate::workbook::Model;
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_parser::ast::{Expr, UnaryOp};
use xlcalc_parser::parse;
use xlcalc_parser::print::print;

pub const XLFN: &[&str] = &[
    "ACOT",
    "ACOTH",
    "AGGREGATE",
    "ANCHORARRAY",
    "ARABIC",
    "ARRAYTOTEXT",
    "BASE",
    "BETA.DIST",
    "BETA.INV",
    "BINOM.DIST",
    "BINOM.DIST.RANGE",
    "BINOM.INV",
    "BITAND",
    "BITLSHIFT",
    "BITOR",
    "BITRSHIFT",
    "BITXOR",
    "BYCOL",
    "BYROW",
    "CEILING.MATH",
    "CEILING.PRECISE",
    "CHISQ.DIST",
    "CHISQ.DIST.RT",
    "CHISQ.INV",
    "CHISQ.INV.RT",
    "CHISQ.TEST",
    "CHOOSECOLS",
    "CHOOSEROWS",
    "COMBINA",
    "CONCAT",
    "CONFIDENCE.NORM",
    "CONFIDENCE.T",
    "COT",
    "COTH",
    "COVARIANCE.P",
    "COVARIANCE.S",
    "CSC",
    "CSCH",
    "DAYS",
    "DECIMAL",
    "DROP",
    "ENCODEURL",
    "ERF.PRECISE",
    "ERFC.PRECISE",
    "EXPAND",
    "EXPON.DIST",
    "F.DIST",
    "F.DIST.RT",
    "F.INV",
    "F.INV.RT",
    "F.TEST",
    "FIELDVALUE",
    "FILTERXML",
    "FLOOR.MATH",
    "FLOOR.PRECISE",
    "FORECAST.ETS",
    "FORECAST.ETS.CONFINT",
    "FORECAST.ETS.SEASONALITY",
    "FORECAST.ETS.STAT",
    "FORECAST.LINEAR",
    "FORMULATEXT",
    "GAMMA",
    "GAMMA.DIST",
    "GAMMA.INV",
    "GAMMALN.PRECISE",
    "GAUSS",
    "HSTACK",
    "HYPGEOM.DIST",
    "IFNA",
    "IFS",
    "IMAGE",
    "IMCOSH",
    "IMCOT",
    "IMCSC",
    "IMCSCH",
    "IMSEC",
    "IMSECH",
    "IMSINH",
    "IMTAN",
    "ISFORMULA",
    "ISOMITTED",
    "ISOWEEKNUM",
    "LAMBDA",
    "LET",
    "LOGNORM.DIST",
    "LOGNORM.INV",
    "MAKEARRAY",
    "MAP",
    "MAXIFS",
    "MINIFS",
    "MODE.MULT",
    "MODE.SNGL",
    "MUNIT",
    "NEGBINOM.DIST",
    "NORM.DIST",
    "NORM.INV",
    "NORM.S.DIST",
    "NORM.S.INV",
    "NUMBERVALUE",
    "PDURATION",
    "PERCENTILE.EXC",
    "PERCENTILE.INC",
    "PERCENTRANK.EXC",
    "PERCENTRANK.INC",
    "PERMUTATIONA",
    "PHI",
    "POISSON.DIST",
    "QUARTILE.EXC",
    "QUARTILE.INC",
    "RANDARRAY",
    "RANK.AVG",
    "RANK.EQ",
    "REDUCE",
    "RRI",
    "SCAN",
    "SEC",
    "SECH",
    "SEQUENCE",
    "SHEET",
    "SHEETS",
    "SINGLE",
    "SKEW.P",
    "SORTBY",
    "STDEV.P",
    "STDEV.S",
    "STOCKHISTORY",
    "SWITCH",
    "T.DIST",
    "T.DIST.2T",
    "T.DIST.RT",
    "T.INV",
    "T.INV.2T",
    "T.TEST",
    "TAKE",
    "TEXTAFTER",
    "TEXTBEFORE",
    "TEXTJOIN",
    "TEXTSPLIT",
    "TOCOL",
    "TOROW",
    "UNICHAR",
    "UNICODE",
    "UNIQUE",
    "VALUETOTEXT",
    "VAR.P",
    "VAR.S",
    "VSTACK",
    "WEBSERVICE",
    "WEIBULL.DIST",
    "WRAPCOLS",
    "WRAPROWS",
    "XLOOKUP",
    "XMATCH",
    "XOR",
    "Z.TEST",
];

pub const XLWS: &[&str] = &["FILTER", "SORT"];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FileFormulaKind {
    Plain,

    Dynamic { spill: Rect },

    Array(Rect),
}

#[derive(Clone, Debug, PartialEq)]
pub struct FileFormula {
    pub text: String,
    pub kind: FileFormulaKind,
}

pub fn to_file(model: &Model, text: &str, host: Option<CellAddr>) -> String {
    let body = text.strip_prefix('=').unwrap_or(text);
    match parse(body) {
        Ok(e) => {
            let mut cx = Ctx {
                model,
                host,
                scope: Vec::new(),
            };
            let tree = cx.walk(e);
            let text = print(&tree);
            tree.drop_deep();
            if text.contains('[') || text.contains('!') {
                model.ext_file_indexes(&text)
            } else {
                text
            }
        }
        Err(_) => body.to_string(),
    }
}
pub struct Ctx<'a> {
    pub model: &'a Model,
    pub host: Option<CellAddr>,

    pub scope: Vec<String>,
}

pub fn file_prefix(name: &str) -> &'static str {
    let up = name.to_uppercase();
    if XLWS.contains(&up.as_str()) {
        "_xlfn._xlws."
    } else if XLFN.contains(&up.as_str()) {
        "_xlfn."
    } else {
        ""
    }
}
pub fn prefixed(name: &str) -> String {
    let bare = xlcalc_parser::strip_prefixes(name);
    let up = bare.to_uppercase();
    if XLWS.contains(&up.as_str()) {
        format!("_xlfn._xlws.{bare}")
    } else if XLFN.contains(&up.as_str()) {
        format!("_xlfn.{bare}")
    } else {
        bare.to_string()
    }
}
pub fn param_name(e: &Expr) -> Option<String> {
    match e.unwrap_ws() {
        Expr::Name { sheet: None, name } => Some(name.clone()),

        Expr::StructRef { table: None, spec } if !spec.is_empty() && !spec.contains(['[', ',']) => {
            Some(spec.clone())
        }
        _ => None,
    }
}
pub fn strip_ws(e: Expr) -> Expr {
    match e {
        Expr::Ws { expr, .. } => strip_ws(*expr),
        e => e,
    }
}
impl Ctx<'_> {
    pub fn bound(&self, name: &str) -> bool {
        let up = name.to_uppercase();
        self.scope.contains(&up)
    }

    pub fn structured(&self, table: Option<String>, spec: String) -> Expr {
        let table = table.or_else(|| {
            self.host
                .and_then(|h| self.model.table_at(h))
                .map(|t| t.name.clone())
        });

        let table = table.map(|t| match self.model.table_by_name(&t) {
            Some(x) => x.disp.clone(),
            None => t,
        });
        let spec = match spec.strip_prefix('@') {
            Some("") => "[#This Row]".to_string(),
            Some(rest) if rest.starts_with('[') => format!("[[#This Row],{rest}]"),
            Some(rest) => format!("[[#This Row],[{rest}]]"),
            None => spec,
        };

        let spec = match spec.strip_prefix('[').and_then(|s| s.strip_suffix(']')) {
            Some(inner) if spec.starts_with("[[#This Row]") => inner.to_string(),
            _ if spec == "[#This Row]" => "#This Row".to_string(),
            _ => spec,
        };
        Expr::StructRef { table, spec }
    }

    pub fn func(&mut self, name: String, args: Vec<Expr>) -> Expr {
        if self.bound(&name) {
            let args = args.into_iter().map(|a| self.walk(a)).collect();
            return Expr::Func {
                name: format!("_xlpm.{name}"),
                args,
            };
        }
        let bare = xlcalc_parser::strip_prefixes(&name).to_uppercase();
        let n = args.len();
        let params: Vec<usize> = match bare.as_str() {
            "LET" => (0..n.saturating_sub(1)).step_by(2).collect(),
            "LAMBDA" => (0..n.saturating_sub(1)).collect(),
            _ => Vec::new(),
        };
        let depth = self.scope.len();
        let mut out = Vec::with_capacity(n);
        for (i, a) in args.into_iter().enumerate() {
            if params.contains(&i) {
                if let Some(p) = param_name(&a) {
                    self.scope.push(p.to_uppercase());
                    out.push(if matches!(a.unwrap_ws(), Expr::StructRef { .. }) {
                        Expr::StructRef {
                            table: None,
                            spec: format!("_xlpm.{p}"),
                        }
                    } else {
                        Expr::Name {
                            sheet: None,
                            name: format!("_xlpm.{p}"),
                        }
                    });
                    continue;
                }
            }
            out.push(self.walk(a));
        }
        self.scope.truncate(depth);
        Expr::Func {
            name: prefixed(&name),
            args: out,
        }
    }

    pub fn is_table_name(&self, name: &str) -> bool {
        let up = name.to_uppercase();
        let named = match self.host {
            Some(h) => self.model.names.lookup(&up, h.sheet).is_some(),
            None => self
                .model
                .names
                .iter()
                .any(|n| n.name.eq_ignore_ascii_case(name)),
        };
        !named
            && self
                .model
                .tables
                .iter()
                .any(|t| t.name.eq_ignore_ascii_case(name))
    }

    pub fn walk(&mut self, e: Expr) -> Expr {
        crate::deep(|| match e {
            Expr::Name { sheet: None, name } if self.bound(&name) => Expr::Name {
                sheet: None,
                name: format!("_xlpm.{name}"),
            },

            Expr::Name { sheet: None, name } if self.is_table_name(&name) => Expr::Name {
                sheet: None,
                name: format!("{name}[]"),
            },
            Expr::StructRef { table, spec } => self.structured(table, spec),
            Expr::Func { name, args } => self.func(name, args),
            Expr::Call { callee, args } => Expr::Call {
                callee: Box::new(self.walk(*callee)),
                args: args.into_iter().map(|a| self.walk(a)).collect(),
            },
            Expr::Unary {
                op: UnaryOp::Implicit,
                expr,
            } => Expr::Func {
                name: "_xlfn.SINGLE".into(),
                args: vec![self.walk(strip_ws(*expr))],
            },
            Expr::Unary { op, expr } => Expr::Unary {
                op,
                expr: Box::new(self.walk(*expr)),
            },
            Expr::Spill(x) => Expr::Func {
                name: "_xlfn.ANCHORARRAY".into(),
                args: vec![self.walk(strip_ws(*x))],
            },
            Expr::Percent(x) => Expr::Percent(Box::new(self.walk(*x))),
            Expr::Paren(x) => Expr::Paren(Box::new(self.walk(*x))),
            Expr::Field { expr, field } => Expr::Field {
                expr: Box::new(self.walk(*expr)),
                field,
            },
            Expr::Binary { op, left, right } => Expr::Binary {
                op,
                left: Box::new(self.walk(*left)),
                right: Box::new(self.walk(*right)),
            },
            Expr::Ws {
                before,
                after,
                expr,
            } => Expr::Ws {
                before,
                after,
                expr: Box::new(self.walk(*expr)),
            },
            e => e,
        })
    }
}

pub const HIDDEN_PLAIN: &[&str] = &[
    "AVERAGEIF",
    "AVERAGEIFS",
    "BAHTTEXT",
    "COUNTIFS",
    "CUBEKPIMEMBER",
    "CUBEMEMBER",
    "CUBEMEMBERPROPERTY",
    "CUBERANKEDMEMBER",
    "CUBESET",
    "CUBESETCOUNT",
    "CUBEVALUE",
    "IFERROR",
    "ISO.CEILING",
    "ISTHAIDIGIT",
    "NETWORKDAYS.INTL",
    "ROUNDBAHTDOWN",
    "ROUNDBAHTUP",
    "RTD",
    "SUMIFS",
    "THAIDAYOFWEEK",
    "THAIDIGIT",
    "THAIMONTHOFYEAR",
    "THAINUMSOUND",
    "THAINUMSTRING",
    "THAISTRINGLENGTH",
    "THAIYEAR",
    "WORKDAY.INTL",
];

pub fn hidden_name_for_call(name: &str) -> Option<String> {
    let up = xlcalc_parser::strip_prefixes(name).to_uppercase();
    let id = xlcalc_formula::meta::lookup(&up)?;
    let def = xlcalc_formula::meta::of(id).name;
    if HIDDEN_PLAIN.contains(&def) {
        return Some(format!("_xlfn.{def}"));
    }
    if file_prefix(def).is_empty() {
        return None;
    }
    hidden_tokens(&prefixed(def)).into_iter().next()
}

pub fn hidden_tokens(text: &str) -> Vec<String> {
    let b = text.as_bytes();
    let ok = |c: u8| c.is_ascii_alphanumeric() || c == b'_' || c == b'.';
    let mut out = Vec::new();
    let mut i = 0;
    while i < b.len() {
        match b[i] {
            q @ (b'"' | b'\'') => {
                i += 1;
                while i < b.len() {
                    if b[i] == q {
                        if b.get(i + 1) == Some(&q) {
                            i += 2;
                            continue;
                        }
                        break;
                    }
                    i += 1;
                }
                i += 1;
            }
            b'_' if text[i..].starts_with("_xlfn.") || text[i..].starts_with("_xlpm.") => {
                if i > 0 && (ok(b[i - 1]) || b[i - 1] == b'!') {
                    i += 1;
                    continue;
                }
                let mut j = i;
                while j < b.len() && ok(b[j]) {
                    j += 1;
                }
                out.push(text[i..j].to_string());
                i = j;
            }
            _ => i += 1,
        }
    }
    out
}

static FUNC_HIDDEN: std::sync::LazyLock<Vec<(bool, bool)>> = std::sync::LazyLock::new(|| {
    (0..xlcalc_formula::meta::count())
        .map(|i| {
            let name = xlcalc_formula::meta::of(i as xlcalc_formula::meta::FuncId).name;
            (!file_prefix(name).is_empty(), HIDDEN_PLAIN.contains(&name))
        })
        .collect()
});
pub fn func_hidden_class(id: xlcalc_formula::meta::FuncId) -> (bool, bool) {
    FUNC_HIDDEN[id as usize]
}

static FUNC_PREFIX_TOKEN: std::sync::LazyLock<Vec<Option<String>>> =
    std::sync::LazyLock::new(|| {
        (0..xlcalc_formula::meta::count())
            .map(|i| {
                let name = xlcalc_formula::meta::of(i as xlcalc_formula::meta::FuncId).name;
                if file_prefix(name).is_empty() {
                    None
                } else {
                    hidden_tokens(&prefixed(name)).into_iter().next()
                }
            })
            .collect()
    });

pub fn func_prefix_token(id: xlcalc_formula::meta::FuncId) -> Option<&'static str> {
    FUNC_PREFIX_TOKEN[id as usize].as_deref()
}
impl crate::workbook::Model {
    pub fn data_tables(&self) -> &[DataTable] {
        &self.data_tables
    }
}
