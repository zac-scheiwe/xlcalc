use crate::workbook::names::NameIndex;
use crate::workbook::Model;
use rustc_hash::FxHashSet;
use std::sync::Arc;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_fnlib::input;
use xlcalc_formula::meta;
use xlcalc_parser::ast::{BinOp, Expr, RefKind, SheetSpec, UnaryOp};
use xlcalc_parser::parse;
use xlcalc_parser::print::print;

#[derive(Default)]
pub struct LegacyEnv {
    sheet_bound: Vec<String>,

    linked: Vec<String>,

    tables: Vec<(String, bool)>,

    host_table: Option<String>,

    name_defs: Option<Arc<NameIndex>>,

    sheet_ids: Vec<(String, SheetId)>,

    host_sheet: Option<String>,

    known: Option<Known>,
}

pub struct Known {
    pub names: Arc<NameIndex>,
    pub excluded: FxHashSet<String>,
}
pub fn undefined_name(env: &LegacyEnv, name: &str) -> bool {
    let up = name.to_uppercase();
    env.known
        .as_ref()
        .is_some_and(|v| !v.names.all.contains(&up) || v.excluded.contains(&up))
}

pub fn is_span3d(e: &Expr) -> bool {
    matches!(e, Expr::Ref { sheet: Some(SheetSpec::Range(a, b)), .. } if !a.eq_ignore_ascii_case(b))
}

pub enum StructKind {
    Single,

    Column(String),

    Multi,
}

pub const GRB_ALL: u32 = 0x01;
pub const GRB_HEADERS: u32 = 0x02;
pub const GRB_DATA: u32 = 0x04;
pub const GRB_TOTALS: u32 = 0x08;
pub const GRB_THIS_ROW: u32 = 0x10;

pub fn split_top(s: &str, sep: char) -> Vec<&str> {
    let (mut depth, mut esc, mut start) = (0u32, false, 0usize);
    let mut out = Vec::new();
    for (i, c) in s.char_indices() {
        if esc {
            esc = false;
            continue;
        }
        match c {
            '\'' => esc = true,
            '[' => depth += 1,
            ']' => depth = depth.saturating_sub(1),
            c if c == sep && depth == 0 => {
                out.push(s[start..i].trim());
                start = i + c.len_utf8();
            }
            _ => {}
        }
    }
    out.push(s[start..].trim());
    out
}
pub fn struct_inner(s: &str) -> &str {
    let s = s.trim();
    s.strip_prefix('[')
        .and_then(|x| x.strip_suffix(']'))
        .unwrap_or(s)
}

pub fn struct_shape(spec: &str) -> Option<(usize, u32, Option<String>)> {
    let spec = spec.trim();
    let (spec, this_row) = match spec.strip_prefix('@') {
        Some(rest) => (rest.trim(), true),
        None => (spec, false),
    };
    let (mut flags, mut cols, mut bare) = (if this_row { GRB_THIS_ROW } else { 0 }, 0usize, None);
    let items: Vec<&str> = if spec.is_empty() {
        vec![]
    } else if spec.starts_with('[') || spec.starts_with('#') {
        split_top(spec, ',')
    } else {
        vec![spec]
    };
    let one_item = items.len() == 1 && !this_row;
    for it in &items {
        let ends = split_top(it, ':');
        let name = struct_inner(ends[0]);
        let row_bit = match name.to_lowercase().as_str() {
            "#all" => Some(GRB_ALL),
            "#headers" => Some(GRB_HEADERS),
            "#data" => Some(GRB_DATA),
            "#totals" => Some(GRB_TOTALS),
            "#this row" => Some(GRB_THIS_ROW),
            n if n.starts_with('#') => return None,
            _ => None,
        };
        match (row_bit, ends.get(1)) {
            (Some(b), None) => flags |= b,
            (Some(_), Some(_)) => return None,
            (None, None) => {
                cols += 1;
                if one_item {
                    bare = Some(name.to_string());
                }
            }

            (None, Some(_)) => cols += 2,
        }
    }
    Some((cols, flags, bare))
}

pub fn struct_kind(spec: &str) -> StructKind {
    let Some((cols, flags, bare)) = struct_shape(spec) else {
        return StructKind::Multi;
    };
    if cols == 1 && matches!(flags, GRB_HEADERS | GRB_TOTALS | GRB_THIS_ROW) {
        return StructKind::Single;
    }
    match bare {
        Some(name) if cols == 1 && flags == 0 => StructKind::Column(name),
        _ => StructKind::Multi,
    }
}

pub fn is_single_cell(env: &LegacyEnv, e: &Expr) -> bool {
    match e.unwrap_ws() {
        Expr::StructRef { spec, .. } => matches!(struct_kind(spec), StructKind::Single),

        x @ Expr::Name { .. } => defined_name(env, x).is_some_and(|i| i & 3 == 0),
        x => {
            matches!(
                x,
                Expr::Ref {
                    kind: RefKind::Cell { .. },
                    ..
                }
            ) && !is_span3d(x)
        }
    }
}

pub fn is_undefined_name(env: &LegacyEnv, e: &Expr) -> bool {
    matches!(e.unwrap_ws(), Expr::Name { sheet: None, name } if undefined_name(env, name))
}

pub fn name_out_of_scope(env: &LegacyEnv, e: &Expr) -> bool {
    match e {
        Expr::Name {
            sheet: Some(SheetSpec::Single(_)),
            ..
        } => true,
        Expr::Name { name, sheet: None } => {
            let up = name.to_uppercase();
            env.host_sheet.is_some()
                && env
                    .name_defs
                    .as_ref()
                    .is_some_and(|i| i.merged.contains_key(&up))
        }
        _ => false,
    }
}

pub fn is_linked_name(env: &LegacyEnv, e: &Expr) -> bool {
    let Expr::Name {
        name,
        sheet: Some(SheetSpec::Single(book)),
    } = e
    else {
        return false;
    };
    let key = format!("{}!{}", book.to_uppercase(), name.to_uppercase());
    env.linked.contains(&key)
}

pub fn is_sheet_bound_name(env: &LegacyEnv, e: &Expr) -> bool {
    let Expr::Name {
        name,
        sheet: Some(SheetSpec::Single(book)),
    } = e
    else {
        return false;
    };
    let key = format!("{}!{}", book.to_uppercase(), name.to_uppercase());
    env.sheet_bound.contains(&key)
}

pub fn is_table_name(env: &LegacyEnv, name: &str) -> bool {
    let up = name.to_uppercase();
    env.tables.iter().any(|(n, _)| *n == up)
}

pub fn table_has_many_rows(env: &LegacyEnv, table: Option<&str>) -> bool {
    let key = match table {
        Some(t) => Some(t.to_uppercase()),
        None => env.host_table.clone(),
    };
    key.is_some_and(|k| env.tables.iter().any(|(n, many)| *n == k && *many))
}
pub fn is_multi_ref(env: &LegacyEnv, e: &Expr) -> bool {
    match e {
        Expr::StructRef { spec, .. } => !matches!(struct_kind(spec), StructKind::Single),
        Expr::Name { name, .. } => {
            if let Some(info) = defined_name(env, e) {
                return info & 3 != 0;
            }

            is_table_name(env, name)
        }

        Expr::Ref { kind, .. } => !matches!(kind, RefKind::Cell { .. }) || is_span3d(e),

        Expr::Binary {
            op: BinOp::Intersect,
            left,
            right,
        } => !is_single_cell(env, left) && !is_single_cell(env, right),
        Expr::Binary {
            op: BinOp::Range, ..
        } => true,

        Expr::Spill(_) => true,
        _ => false,
    }
}

pub type OneDim = Option<String>;

pub fn one_dimensional(env: &LegacyEnv, e: &Expr) -> Option<OneDim> {
    match e.unwrap_ws() {
        n @ Expr::Name { .. } => defined_name_raw(env, n).and_then(|(_, d, _)| d),
        x => ptg_1d(env, x),
    }
}

pub fn ptg_1d(env: &LegacyEnv, e: &Expr) -> Option<OneDim> {
    match e {
        Expr::StructRef { table, spec } => {
            let (cols, flags, _) = struct_shape(spec)?;
            (cols == 1 && flags & !GRB_DATA == 0).then(|| match table {
                Some(t) => Some(t.to_uppercase()),
                None => env.host_table.clone(),
            })
        }
        x => area_1d(x).then_some(None),
    }
}
pub fn at(e: Expr) -> Expr {
    Expr::Unary {
        op: UnaryOp::Implicit,
        expr: Box::new(e),
    }
}

pub fn strip_at(e: Expr) -> Expr {
    crate::deep(|| strip_at_inner(e))
}
pub fn strip_at_inner(e: Expr) -> Expr {
    match e {
        Expr::Unary {
            op: UnaryOp::Implicit,
            expr,
        } => strip_at(*expr),
        Expr::Unary { op, expr } => Expr::Unary {
            op,
            expr: Box::new(strip_at(*expr)),
        },
        Expr::Ws {
            before,
            after,
            expr,
        } => Expr::Ws {
            before,
            after,
            expr: Box::new(strip_at(*expr)),
        },
        Expr::Paren(x) => Expr::Paren(Box::new(strip_at(*x))),
        Expr::Percent(x) => Expr::Percent(Box::new(strip_at(*x))),
        Expr::Spill(x) => Expr::Spill(Box::new(strip_at(*x))),
        Expr::Binary { op, left, right } => Expr::Binary {
            op,
            left: Box::new(strip_at(*left)),
            right: Box::new(strip_at(*right)),
        },
        Expr::Func { name, args } => Expr::Func {
            name,
            args: args.into_iter().map(strip_at).collect(),
        },
        Expr::Call { callee, args } => Expr::Call {
            callee: Box::new(strip_at(*callee)),
            args: args.into_iter().map(strip_at).collect(),
        },
        e => e,
    }
}

pub fn strip_known_prefixes(e: Expr) -> Expr {
    let go = |x: Box<Expr>| Box::new(strip_known_prefixes(*x));
    match e {
        Expr::Func { name, args } => {
            let bare = xlcalc_parser::strip_prefixes(&name);
            let u = bare.to_uppercase();
            let known = matches!(u.as_str(), "LET" | "LAMBDA") || meta::lookup(&u).is_some();
            Expr::Func {
                name: if known { bare.to_string() } else { name },
                args: args.into_iter().map(strip_known_prefixes).collect(),
            }
        }
        Expr::Unary { op, expr } => Expr::Unary { op, expr: go(expr) },
        Expr::Ws {
            before,
            after,
            expr,
        } => Expr::Ws {
            before,
            after,
            expr: go(expr),
        },
        Expr::Paren(x) => Expr::Paren(go(x)),
        Expr::Percent(x) => Expr::Percent(go(x)),
        Expr::Spill(x) => Expr::Spill(go(x)),
        Expr::Binary { op, left, right } => Expr::Binary {
            op,
            left: go(left),
            right: go(right),
        },
        Expr::Call { callee, args } => Expr::Call {
            callee: go(callee),
            args: args.into_iter().map(strip_known_prefixes).collect(),
        },
        e => e,
    }
}

pub fn legacy_to_dynamic_in(wb: &Model, mut env: LegacyEnv, text: &str) -> String {
    let text = input::auto_close_call(text);
    let Ok(e) = parse(&text) else {
        return format!("={text}");
    };
    let e = strip_known_prefixes(e);

    let known = Known {
        names: wb.names.index(),
        excluded: wb.names.macro_keys(),
    };
    env.known = Some(known);
    format!("={}", print(&crate::legacy_pass::annotate(&env, e)))
}

pub fn mark_quoted_names(t: &str) -> String {
    let b: Vec<char> = t.chars().collect();
    let mut out = String::new();
    let (mut i, mut in_str) = (0, false);
    while i < b.len() {
        if b[i] == '"' {
            in_str = !in_str;
        }
        if !in_str && b[i] == '\'' {
            if let Some(len) = b[i + 1..].iter().position(|&c| c == '\'') {
                let w: String = b[i + 1..i + 1 + len].iter().collect();
                let after = b.get(i + len + 2);
                if xlcalc_parser::r1c1::forced_name(&w)
                    && !matches!(after, Some('!' | ':'))
                    && !(i > 0 && matches!(b[i - 1], '!' | ':'))
                {
                    out.push('\u{1}');
                    out.push_str(&w);
                    i += len + 2;
                    continue;
                }
            }
        }
        out.push(b[i]);
        i += 1;
    }
    out
}

pub fn marks_to_quotes(t: &str) -> String {
    let mut out = String::new();
    let mut word = false;
    for c in t.chars() {
        if c == '\u{1}' {
            out.push('\'');
            word = true;
        } else if word && !(c.is_alphanumeric() || matches!(c, '_' | '.' | '\\' | '?')) {
            out.push('\'');
            out.push(c);
            word = false;
        } else {
            out.push(c);
        }
    }
    if word {
        out.push('\'');
    }
    out
}

pub fn legacy_loses_marks(wb: &Model, host: CellAddr, legacy: &str, shown: &str) -> bool {
    let Some(body) = legacy.strip_prefix('=') else {
        return false;
    };
    let da = legacy_to_dynamic_in(wb, LegacyEnv::at(wb, host), &mark_quoted_names(body));
    marks_to_quotes(&da) != shown
}

pub fn legacy_reads_back(wb: &Model, host: CellAddr, legacy: &str, shown: &str) -> bool {
    let Some(body) = legacy.strip_prefix('=') else {
        return false;
    };
    let da = legacy_to_dynamic_in(wb, LegacyEnv::at(wb, host), body);
    da == shown
}

pub fn legacy_entry_is_scalar(wb: &Model, shown: &str) -> bool {
    let Some(body) = shown.strip_prefix('=') else {
        return false;
    };

    if body.contains('[') || body.contains("#REF!") || body.contains("Book1!") {
        return false;
    }
    let Ok(e) = parse(body) else {
        return false;
    };
    uses_name(&e, wb) == Some(true)
}

pub fn uses_name(e: &Expr, wb: &Model) -> Option<bool> {
    let mut names = Vec::new();
    collect_names(e, &mut names);
    if names.iter().any(|(_, n)| wb.table_by_name(n).is_some()) {
        return None;
    }

    let mut vars = Vec::new();
    let_vars(e, &mut vars);
    let defined = |q: &Option<SheetSpec>, n: &str| {
        let k = n.to_uppercase();

        if let Some(SheetSpec::Single(b)) = q {
            if wb.sheet_by_name(b).is_none() && wb.ext_name_scalar(b, n).is_some() {
                return true;
            }
        }
        wb.names.index().all.contains(&k) || vars.contains(&k)
    };
    if !names.iter().all(|(q, n)| defined(q, n)) {
        return None;
    }
    Some(!names.is_empty())
}
pub fn let_vars(e: &Expr, out: &mut Vec<String>) {
    crate::deep(|| match e {
        Expr::Func { name, args } => {
            if name.eq_ignore_ascii_case("LET") || name.eq_ignore_ascii_case("_xlfn.LET") {
                for a in args.iter().step_by(2).take(args.len() / 2) {
                    if let Expr::Name { name, .. } = a.unwrap_ws() {
                        out.push(name.to_uppercase());
                    }
                }
            }
            args.iter().for_each(|a| let_vars(a, out));
        }
        Expr::Ws { expr, .. }
        | Expr::Paren(expr)
        | Expr::Percent(expr)
        | Expr::Spill(expr)
        | Expr::Unary { expr, .. }
        | Expr::Field { expr, .. } => let_vars(expr, out),
        Expr::Binary { left, right, .. } => {
            let_vars(left, out);
            let_vars(right, out);
        }
        _ => {}
    })
}
pub fn collect_names<'a>(e: &'a Expr, out: &mut Vec<(&'a Option<SheetSpec>, &'a str)>) {
    crate::deep(|| match e {
        Expr::Name { name, sheet } => out.push((sheet, name)),
        Expr::Ws { expr, .. }
        | Expr::Paren(expr)
        | Expr::Percent(expr)
        | Expr::Spill(expr)
        | Expr::Unary { expr, .. }
        | Expr::Field { expr, .. } => collect_names(expr, out),
        Expr::Binary { left, right, .. } => {
            collect_names(left, out);
            collect_names(right, out);
        }
        Expr::Func { args, .. } => args.iter().for_each(|a| collect_names(a, out)),
        Expr::Call { callee, args } => {
            collect_names(callee, out);
            args.iter().for_each(|a| collect_names(a, out));
        }
        _ => {}
    })
}

pub fn first_ptg(e: &Expr) -> &Expr {
    match e {
        Expr::Ws { expr, .. }
        | Expr::Paren(expr)
        | Expr::Percent(expr)
        | Expr::Spill(expr)
        | Expr::Unary { expr, .. }
        | Expr::Field { expr, .. } => first_ptg(expr),

        Expr::Binary {
            op: BinOp::Range | BinOp::Intersect | BinOp::Union,
            ..
        } => e,
        Expr::Binary { left, .. } => first_ptg(left),
        Expr::Func { args, .. } => args.first().map_or(e, first_ptg),
        Expr::Call { callee, .. } => first_ptg(callee),
        e => e,
    }
}

pub fn name_def_info(def: &Expr) -> u8 {
    match def.unwrap_ws() {
        Expr::Number(n) => xlcalc_formula::legacy_single::int_flags(*n),
        Expr::Text(_) | Expr::Bool(_) => 0,

        Expr::Error(_) | Expr::DeadRef(_) => 0,
        x @ Expr::Ref { kind, .. } => match kind {
            RefKind::Cell { .. } if is_span3d(x) => 3,
            RefKind::Cell { .. } => 0,
            _ => 2,
        },
        Expr::Array(_) => 1,
        _ => 3,
    }
}

pub fn name_def_can_multi(def: &Expr) -> bool {
    match def.unwrap_ws() {
        Expr::Number(_) | Expr::Text(_) | Expr::Bool(_) | Expr::Error(_) => false,
        x @ Expr::Ref {
            kind: RefKind::Cell { .. },
            ..
        } => is_span3d(x),
        _ => true,
    }
}

pub fn name_def_1d(def: &Expr) -> Option<OneDim> {
    ptg_1d(&LegacyEnv::default(), first_ptg(def))
}

pub fn area_1d(e: &Expr) -> bool {
    let same = |a: &xlcalc_parser::ast::Coord, b: &xlcalc_parser::ast::Coord| a.abs == b.abs;
    match e {
        Expr::Ref {
            kind: RefKind::Area { r0, c0, r1, c1 },
            ..
        } => {
            same(r0, r1)
                && same(c0, c1)
                && ((c0.index == c1.index && r0.index != r1.index)
                    || (r0.index == r1.index && c0.index != c1.index))
        }
        Expr::Ref {
            kind: RefKind::Cols { c0, c1 },
            ..
        } => same(c0, c1) && c0.index == c1.index,
        Expr::Ref {
            kind: RefKind::Rows { r0, r1 },
            ..
        } => same(r0, r1) && r0.index == r1.index,
        _ => false,
    }
}

impl LegacyEnv {
    pub fn at(wb: &Model, host: CellAddr) -> Self {
        let mut tables = Vec::new();
        for t in wb.tables() {
            let (first, last) = t.data_rows();
            let many = last > first;
            tables.push((t.name.to_uppercase(), many));

            let display = t.disp.to_uppercase();
            if display != t.name.to_uppercase() {
                tables.push((display, many));
            }
        }
        LegacyEnv {
            sheet_bound: wb.ext_sheet_bound_names(),
            linked: wb.ext_link_names(),
            tables,
            host_table: wb.table_at(host).map(|t| t.name.to_uppercase()),
            name_defs: Some(wb.names.index()),
            sheet_ids: wb.sheets().map(|s| (s.name.to_uppercase(), s.id)).collect(),
            host_sheet: wb.sheet(host.sheet).map(|s| s.name.to_uppercase()),
            known: None,
        }
    }

    pub fn info(wb: &Model, host: CellAddr) -> Self {
        let mut env = Self::at(wb, host);
        env.known = Some(Known {
            names: wb.names.index(),
            excluded: FxHashSet::default(),
        });
        env
    }
}

pub type DefInfo = (u8, Option<OneDim>, bool);

pub fn definition_info(refers_to: &str) -> Option<DefInfo> {
    let def = parse(refers_to.trim_start_matches('=')).ok()?;
    Some((
        name_def_info(&def),
        name_def_1d(&def),
        name_def_can_multi(&def),
    ))
}

pub fn defined_name(env: &LegacyEnv, e: &Expr) -> Option<u8> {
    defined_name_raw(env, e).map(|(i, ..)| i)
}
pub fn defined_name_raw(env: &LegacyEnv, e: &Expr) -> Option<DefInfo> {
    match e.unwrap_ws() {
        Expr::Name { name, sheet } => {
            let up = name.to_uppercase();
            let names = env.name_defs.as_ref()?;

            let in_sheet = |sheet: &str| {
                let id = env.sheet_ids.iter().find(|(n, _)| n == sheet).map(|x| x.1);
                id.and_then(|id| names.scoped.get(&(Some(id), up.clone())))
                    .or_else(|| names.scoped.get(&(None, up.clone())))
                    .cloned()
            };
            match sheet {
                Some(SheetSpec::Single(sh)) => in_sheet(&sh.to_uppercase()),
                Some(_) => None,
                None => match env.host_sheet.as_deref() {
                    Some(host) => in_sheet(host),

                    None => names.merged.get(&up).cloned(),
                },
            }
        }
        _ => None,
    }
}

pub fn leaf_info(env: &LegacyEnv, e: &Expr) -> u8 {
    match e.unwrap_ws() {
        x @ Expr::Name { .. } => {
            if is_sheet_bound_name(env, x) {
                0
            } else if is_linked_name(env, x) {
                3
            } else if let Some(info) = defined_name(env, x) {
                info
            } else if name_out_of_scope(env, x) {
                3
            } else if is_multi_ref(env, x) {
                2
            } else if is_undefined_name(env, x) {
                3
            } else {
                0
            }
        }
        x @ Expr::Ref { kind, .. } => match kind {
            RefKind::Cell { .. } if is_span3d(x) => 3,
            RefKind::Cell { .. } => 0,
            _ => 2,
        },
        x if is_multi_ref(env, x) => 2,
        _ => 0,
    }
}

pub fn name_root_can_multi(env: &LegacyEnv, e: &Expr) -> Option<bool> {
    defined_name_raw(env, e.unwrap_ws()).map(|(_, _, m)| m)
}

pub fn expr_one_dimensional(env: &LegacyEnv, e: &Expr) -> Option<OneDim> {
    one_dimensional(env, e)
}
