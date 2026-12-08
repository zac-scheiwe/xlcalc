use crate::formula::{CRef, Node, Rc, SheetRef};
use crate::meta;
use xlcalc_core::address::{
    col_to_letters, push_col_letters, CellAddr, SheetId, MAX_COLS, MAX_ROWS,
};
use xlcalc_core::number::format_literal;
use xlcalc_core::Value;
use xlcalc_parser::ast::{BinOp, UnaryOp};
use xlcalc_parser::print::{sheet_name_text, text_literal};

pub trait PrintNames {
    fn sheet_name(&self, id: SheetId) -> Option<String>;

    fn sheet_is_macro(&self, id: SheetId) -> bool;

    fn sheet_position(&self, id: SheetId) -> Option<usize>;

    fn ext_prefix(&self, id: SheetId) -> Option<String>;

    fn ext_span_prefix(&self, a: SheetId, b: SheetId) -> Option<String>;

    fn ext_name_prefix(&self, sheet: &SheetRef) -> Option<String>;

    fn name_text(&self, key: &str, host_sheet: SheetId) -> Option<String>;

    fn is_book_level_name(&self, key: &str, id: SheetId) -> bool;

    fn name_placeholder(&self, display: &str) -> Option<String>;

    fn table_display(&self, table: &str) -> Option<String>;

    fn table_contains(&self, table: &str, sheet: SheetId, row: u32, col: u32) -> Option<bool>;

    fn sheet_text(&self, id: SheetId) -> Option<String> {
        self.sheet_name(id).map(|n| sheet_name_text(&n))
    }

    fn push_sheet_text(&self, id: SheetId, out: &mut String) -> bool {
        self.sheet_text(id).map(|t| out.push_str(&t)).is_some()
    }
}

pub type HostDisplay<'a> = dyn Fn(&str) -> Option<String> + 'a;

struct Printer<'a> {
    model: &'a dyn PrintNames,
    function_host: Option<&'a HostDisplay<'a>>,

    r1c1: bool,
}

pub fn print_node(
    model: &dyn PrintNames,
    function_host: Option<&HostDisplay<'_>>,
    node: &Node,
    host: CellAddr,
) -> String {
    print_with(model, function_host, node, host, false)
}

fn print_with(
    model: &dyn PrintNames,
    function_host: Option<&HostDisplay<'_>>,
    node: &Node,
    host: CellAddr,
    r1c1: bool,
) -> String {
    let mut s = String::with_capacity(32);
    let p = Printer {
        model,
        function_host,
        r1c1,
    };
    write(&p, node, host, &mut s);
    s
}

pub fn pure(node: &Node) -> bool {
    match node {
        Node::Lit(_) | Node::Missing => true,
        Node::Ref(sheet, _) => matches!(sheet, SheetRef::Current | SheetRef::Own),
        Node::Unary(_, x) | Node::Percent(x) | Node::Spill(x) | Node::Paren(x) => pure(x),
        Node::Ws { node, .. } => pure(node),
        Node::Binary(_, a, b) => pure(a) && pure(b),
        Node::Func { args, .. } => args.iter().all(pure),
        _ => false,
    }
}

pub fn printable(node: &Node) -> bool {
    let mut ok = true;
    crate::formula::walk(node, &mut |n| ok &= !matches!(n, Node::Unwritten));
    ok
}

pub fn print_node_r1c1(
    model: &dyn PrintNames,
    function_host: Option<&HostDisplay<'_>>,
    node: &Node,
    host: CellAddr,
) -> String {
    print_with(model, function_host, node, host, true)
}

fn ends_with_ws(n: &Node) -> bool {
    match n {
        Node::Ws { after, .. } => !after.is_empty(),
        Node::Unary(_, x) => ends_with_ws(x),
        _ => false,
    }
}

fn r1c1_call_name(r1c1: bool, func: &str, host: CellAddr) -> String {
    if r1c1 {
        if let Some((r, c, ra, ca)) = xlcalc_core::address::parse_a1_cell(func) {
            let row = if ra {
                format!("R{}", r + 1)
            } else {
                match r as i64 - host.row as i64 {
                    0 => "R".to_string(),
                    d => format!("R[{d}]"),
                }
            };
            let col = if ca {
                format!("C{}", c + 1)
            } else {
                match c as i64 - host.col as i64 {
                    0 => "C".to_string(),
                    d => format!("C[{d}]"),
                }
            };
            return format!("{row}{col}");
        }
    }
    func.to_string()
}

fn axis_r1c1(rc: Rc, letter: char, host: u32, max: u32) -> Option<String> {
    rc.resolve(host, max, false)?;
    Some(match (rc.abs, rc.v) {
        (true, v) => format!("{letter}{}", v + 1),
        (false, 0) => letter.to_string(),
        (false, v) => format!("{letter}[{v}]"),
    })
}

fn cref_text_r1c1(cref: &CRef, host: CellAddr) -> Option<String> {
    let row = |rc| axis_r1c1(rc, 'R', host.row, MAX_ROWS);
    let col = |rc| axis_r1c1(rc, 'C', host.col, MAX_COLS);
    let whole = |a: Rc, b: Rc, max: u32| a.abs && b.abs && a.v == 0 && b.v == max as i32 - 1;
    Some(match *cref {
        CRef::Cell { row: r, col: c } => format!("{}{}", row(r)?, col(c)?),
        CRef::Area { r0, c0, r1, c1 } => {
            if whole(c0, c1, MAX_COLS) {
                format!("{}:{}", row(r0)?, row(r1)?)
            } else if whole(r0, r1, MAX_ROWS) {
                format!("{}:{}", col(c0)?, col(c1)?)
            } else {
                format!("{}{}:{}{}", row(r0)?, col(c0)?, row(r1)?, col(c1)?)
            }
        }
        CRef::Cols { c0, c1 } => {
            let (a, b) = (col(c0)?, col(c1)?);
            if a == b {
                a
            } else {
                format!("{a}:{b}")
            }
        }
        CRef::Rows { r0, r1 } => {
            let (a, b) = (row(r0)?, row(r1)?);
            if a == b {
                a
            } else {
                format!("{a}:{b}")
            }
        }
    })
}

fn literal(v: &Value) -> String {
    match v {
        Value::Number(n) => format_literal(*n),
        Value::Text(t) => text_literal(t),
        Value::Bool(b) => if *b { "TRUE" } else { "FALSE" }.into(),
        Value::Error(e) => e.as_str().into(),
        Value::Array(a) => {
            let mut s = String::from("{");
            for r in 0..a.rows {
                if r > 0 {
                    s.push(';');
                }
                for c in 0..a.cols {
                    if c > 0 {
                        s.push(',');
                    }
                    s.push_str(&literal(a.get(r, c)));
                }
            }
            s.push('}');
            s
        }
        Value::Blank | Value::Lambda(_) => String::new(),
    }
}

fn coord(rc: Rc, host: u32, max: u32) -> Option<(u32, bool)> {
    rc.resolve(host, max, false).map(|v| (v, rc.abs))
}

fn col_text(c: (u32, bool)) -> String {
    format!("{}{}", if c.1 { "$" } else { "" }, col_to_letters(c.0))
}

fn row_text(r: (u32, bool)) -> String {
    format!("{}{}", if r.1 { "$" } else { "" }, r.0 + 1)
}

fn push_col(c: (u32, bool), s: &mut String) {
    if c.1 {
        s.push('$');
    }
    push_col_letters(c.0, s);
}

fn push_row(r: (u32, bool), s: &mut String) {
    use std::fmt::Write;
    if r.1 {
        s.push('$');
    }
    let _ = write!(s, "{}", r.0 + 1);
}

fn push_cref(cref: &CRef, host: CellAddr, s: &mut String) -> Option<()> {
    let row = |rc| coord(rc, host.row, MAX_ROWS);
    let col = |rc| coord(rc, host.col, MAX_COLS);
    match *cref {
        CRef::Cell { row: r, col: c } => {
            let (c, r) = (col(c)?, row(r)?);
            push_col(c, s);
            push_row(r, s);
            Some(())
        }
        CRef::Area { r0, c0, r1, c1 } => {
            let (rr0, rr1, cc0, cc1) = (row(r0)?, row(r1)?, col(c0)?, col(c1)?);
            let whole_cols =
                cc0.0.min(cc1.0) == 0 && cc0.0.max(cc1.0) == MAX_COLS - 1 && cc0.1 == cc1.1;
            let whole_rows =
                rr0.0.min(rr1.0) == 0 && rr0.0.max(rr1.0) == MAX_ROWS - 1 && rr0.1 == rr1.1;
            if whole_cols || whole_rows {
                return None;
            }
            push_col(cc0, s);
            push_row(rr0, s);
            s.push(':');
            push_col(cc1, s);
            push_row(rr1, s);
            Some(())
        }
        _ => None,
    }
}

pub fn cref_on_grid(cref: &CRef, host: CellAddr) -> bool {
    let row = |rc: Rc| rc.resolve(host.row, MAX_ROWS, false).is_some();
    let col = |rc: Rc| rc.resolve(host.col, MAX_COLS, false).is_some();
    match *cref {
        CRef::Cell { row: r, col: c } => row(r) && col(c),
        CRef::Area { r0, c0, r1, c1 } => row(r0) && row(r1) && col(c0) && col(c1),
        CRef::Cols { c0, c1 } => col(c0) && col(c1),
        CRef::Rows { r0, r1 } => row(r0) && row(r1),
    }
}

pub fn cref_text(cref: &CRef, host: CellAddr) -> Option<String> {
    let row = |rc| coord(rc, host.row, MAX_ROWS);
    let col = |rc| coord(rc, host.col, MAX_COLS);
    Some(match *cref {
        CRef::Cell { row: r, col: c } => format!("{}{}", col_text(col(c)?), row_text(row(r)?)),
        CRef::Area { r0, c0, r1, c1 } => {
            let (rr0, rr1, cc0, cc1) = (row(r0)?, row(r1)?, col(c0)?, col(c1)?);
            if cc0.0.min(cc1.0) == 0 && cc0.0.max(cc1.0) == MAX_COLS - 1 && cc0.1 == cc1.1 {
                return Some(format!("{}:{}", row_text(rr0), row_text(rr1)));
            }
            if rr0.0.min(rr1.0) == 0 && rr0.0.max(rr1.0) == MAX_ROWS - 1 && rr0.1 == rr1.1 {
                return Some(format!("{}:{}", col_text(cc0), col_text(cc1)));
            }
            format!(
                "{}{}:{}{}",
                col_text(col(c0)?),
                row_text(row(r0)?),
                col_text(col(c1)?),
                row_text(row(r1)?)
            )
        }
        CRef::Cols { c0, c1 } => {
            let (a, b) = (col(c0)?, col(c1)?);
            if a.0.min(b.0) == 0 && a.0.max(b.0) == MAX_COLS - 1 && a.1 == b.1 {
                format!("$1:${MAX_ROWS}")
            } else {
                format!("{}:{}", col_text(a), col_text(b))
            }
        }
        CRef::Rows { r0, r1 } => format!("{}:{}", row_text(row(r0)?), row_text(row(r1)?)),
    })
}

fn push_sheet_prefix(wb: &Printer<'_>, sheet: &SheetRef, s: &mut String) {
    match sheet {
        SheetRef::Sheet(id) if id.0 < crate::formula::EXT_BASE => {
            if wb.model.push_sheet_text(*id, s) {
                s.push('!');
            } else {
                s.push_str("#REF!");
            }
        }
        _ => s.push_str(&sheet_prefix(wb, sheet)),
    }
}

fn sheet_prefix(wb: &Printer<'_>, sheet: &SheetRef) -> String {
    let name = |id| wb.model.sheet_name(id);
    match sheet {
        SheetRef::Current => String::new(),
        SheetRef::Own => "!".into(),
        SheetRef::Sheet(id) if id.0 >= crate::formula::EXT_BASE => {
            wb.model.ext_prefix(*id).unwrap_or_else(|| "#REF!".into())
        }
        SheetRef::Sheet(id) => match wb.model.sheet_text(*id) {
            Some(n) => format!("{n}!"),
            None => "#REF!".into(),
        },
        SheetRef::Span(a, b) => {
            if a.0 >= crate::formula::EXT_BASE {
                wb.model
                    .ext_span_prefix(*a, *b)
                    .unwrap_or_else(|| "#REF!".into())
            } else {
                match (name(*a), name(*b)) {
                    (Some(x), Some(y)) => {
                        let bare = |id, n: &str| wb.model.sheet_text(id).as_deref() == Some(n);
                        let both_bare = bare(*a, &x) && bare(*b, &y);

                        let (x, y) =
                            match (wb.model.sheet_position(*a), wb.model.sheet_position(*b)) {
                                (Some(p), Some(q)) if p > q => (y, x),
                                _ => (x, y),
                            };
                        let combined = format!("{x}:{y}");
                        if both_bare {
                            format!("{combined}!")
                        } else {
                            format!("'{}'!", combined.replace('\'', "''"))
                        }
                    }
                    _ => "#REF!".into(),
                }
            }
        }

        SheetRef::Missing(n) if n.contains(":[") => format!("'{}'!", n.replace('\x27', "''")),

        SheetRef::Missing(n) if &**n == "#REF!" => "#REF!".into(),

        SheetRef::Missing(n) if n.starts_with('\u{3}') => format!("[{}]", &n[1..]),
        SheetRef::Missing(n) => format!("{}!", sheet_name_text(n)),
    }
}

fn args(wb: &Printer<'_>, args: &[Node], host: CellAddr, s: &mut String) {
    s.push('(');
    for (i, a) in args.iter().enumerate() {
        if i > 0 {
            s.push(',');
        }
        write(wb, a, host, s);
    }
    s.push(')');
}

fn write_ws(
    wb: &Printer<'_>,
    before: &str,
    node: &Node,
    after: &str,
    host: CellAddr,
    s: &mut String,
) {
    match before.split_once('\u{2}') {
        Some((outer, inner)) => {
            s.push_str(outer);
            let mut t = String::new();
            write(wb, node, host, &mut t);
            if t.ends_with(')') {
                t.pop();
                t.push_str(inner);
                t.push(')');
            }
            s.push_str(&t);
        }
        None => {
            s.push_str(before);
            write(wb, node, host, s);
        }
    }
    s.push_str(after);
}

fn write(wb: &Printer<'_>, node: &Node, host: CellAddr, s: &mut String) {
    crate::deep(|| write_inner(wb, node, host, s))
}

fn write_inner(wb: &Printer<'_>, node: &Node, host: CellAddr, s: &mut String) {
    match node {
        Node::Lit(Value::Number(n)) if n.fract() == 0.0 && n.abs() < 1e15 => {
            use std::fmt::Write;
            let _ = write!(s, "{}", *n as i64);
        }
        Node::Lit(v) => s.push_str(&literal(v)),
        Node::Ref(sheet, cref) => match if wb.r1c1 {
            cref_text_r1c1(cref, host)
        } else {
            let at = s.len();
            push_sheet_prefix(wb, sheet, s);
            if push_cref(cref, host, s).is_some() {
                return;
            }
            s.truncate(at);
            cref_text(cref, host)
        } {
            Some(t) => {
                push_sheet_prefix(wb, sheet, s);
                s.push_str(&t);
            }
            None => {
                push_sheet_prefix(wb, sheet, s);
                s.push_str("#REF!");
            }
        },
        Node::Name {
            key,
            display,
            sheet,
        } => {
            if let Some(p) = sheet.as_ref().and_then(|sh| wb.model.ext_name_prefix(sh)) {
                s.push_str(&p);
                s.push_str(display);
                return;
            }
            if let Some(sh) = sheet {
                let book_level = matches!(sh, SheetRef::Sheet(id)
                    if wb.model.is_book_level_name(key, *id));
                match sheet_prefix(wb, sh).as_str() {
                    _ if book_level => s.push_str("Book1!"),

                    "#REF!" => s.push_str("Book1!"),
                    p => s.push_str(p),
                }
            }

            match wb.model.name_text(key, host.sheet) {
                Some(def) => s.push_str(&def),
                None => {
                    let placeholder = wb.model.name_placeholder(display);
                    let t = placeholder.as_deref().unwrap_or(display);

                    let odd = |c: char| {
                        c.is_ascii()
                            && !c.is_ascii_alphanumeric()
                            && !matches!(c, '_' | '.' | '\\' | '?' | '$')
                    };

                    let cell_like = if wb.r1c1 {
                        xlcalc_parser::reads_as_r1c1(t)
                    } else {
                        xlcalc_core::address::parse_a1_cell(t).is_some()
                    };
                    if cell_like || t.chars().any(odd) {
                        s.push('\'');
                        s.push_str(t);
                        s.push('\'');
                    } else {
                        s.push_str(t);
                    }
                }
            }
        }
        Node::NamedCall {
            key,
            display,
            args: a,
        } if wb.model.name_text(key, host.sheet).is_some() => {
            s.push_str(&wb.model.name_text(key, host.sheet).unwrap());
            let _ = display;
            args(wb, a, host, s);
        }
        Node::Local { name, .. } => s.push_str(name),

        Node::Unary(UnaryOp::Neg, x) if matches!(**x, Node::Lit(Value::Number(_))) => {
            let Node::Lit(Value::Number(n)) = **x else {
                unreachable!()
            };
            s.push_str(&format_literal(-n));
        }

        Node::Unary(UnaryOp::Plus, x) if matches!(**x, Node::Lit(Value::Number(_))) => {
            write(wb, x, host, s);
        }

        Node::Unary(UnaryOp::Implicit, x)
            if matches!(x.unwrap_ws(), Node::NamedCall { .. })
                && wb.model.sheet_is_macro(host.sheet) =>
        {
            write(wb, x, host, s);
        }
        Node::Unary(op, x) => {
            s.push_str(match op {
                UnaryOp::Neg => "-",
                UnaryOp::Plus => "+",
                UnaryOp::Implicit => "@",
                UnaryOp::ArrayZero => "",
            });
            write(wb, x, host, s);
        }
        Node::Percent(x) => {
            write(wb, x, host, s);
            s.push('%');
        }
        Node::Spill(x) => {
            write(wb, x, host, s);
            s.push('#');
        }
        Node::Binary(op, a, b) => {
            write(wb, a, host, s);

            let typed = ends_with_ws(a);
            if !(*op == BinOp::Intersect && typed) {
                s.push_str(op.symbol());
            }

            let blanks = typed || matches!(&**b, Node::Ws { before, .. } if !before.is_empty());
            let column_name = *op == BinOp::Range
                && !blanks
                && matches!(a.unwrap_ws(), Node::Name { .. })
                && matches!(b.unwrap_ws(), Node::Name { sheet: None, display, .. }
                    if xlcalc_core::address::letters_to_col(display).is_some());
            if column_name {
                s.push('(');
            }
            write(wb, b, host, s);
            if column_name {
                s.push(')');
            }
        }
        Node::MemErr(_, x) => write(wb, x, host, s),
        Node::Paren(x) => {
            s.push('(');
            write(wb, x, host, s);
            s.push(')');
        }
        Node::Func { id, args: a } if meta::of(*id).name == meta::FIELD_FN && a.len() >= 2 => {
            let mut base = String::new();
            write(wb, &a[0], host, &mut base);

            match base.split_once(':') {
                Some((first, rest)) if a.len() == 3 => {
                    s.push_str(&format!("'{first}':{rest}"));
                }
                _ => s.push_str(&base),
            }
            if let Node::Lit(Value::Text(f)) = &a[1] {
                s.push_str(f);
            }
        }

        Node::Func { id, args: a }
            if meta::of(*id).name == crate::formula::TABLE_FN && a.len() >= 2 =>
        {
            s.push_str("TABLE");
            args(wb, &a[..2], host, s);
        }
        Node::Func { id, args: a } => {
            s.push_str(meta::of(*id).name);
            args(wb, a, host, s);
        }
        Node::NamedCall {
            key,
            display,
            args: a,
        } => {
            if let Some(prefix) = wb.function_host.and_then(|h| h(key)) {
                s.push_str(&prefix);
            } else if let Some((book, func)) = display.rsplit_once('!') {
                match wb.model.ext_name_prefix(&SheetRef::Missing(book.into())) {
                    Some(p) => {
                        s.push_str(&p);
                        s.push_str(&r1c1_call_name(wb.r1c1, func, host));
                    }
                    None => {
                        s.push_str(&sheet_name_text(book));
                        s.push('!');
                        s.push_str(&r1c1_call_name(wb.r1c1, func, host));
                    }
                }
                args(wb, a, host, s);
                return;
            }
            let placeholder = wb.model.name_placeholder(display);
            s.push_str(placeholder.as_deref().unwrap_or(display));
            args(wb, a, host, s);
        }
        Node::Call { callee, args: a } => {
            write(wb, callee, host, s);
            args(wb, a, host, s);
        }
        Node::Let {
            names,
            values,
            body,
            ..
        } => {
            s.push_str("LET(");
            for (n, v) in names.iter().zip(values) {
                let v = match v {
                    Node::Ws {
                        before,
                        after,
                        node,
                    } if before.starts_with('\u{3}') => {
                        let (name_ws, rest) = before[1..].split_once('\u{3}').unwrap_or(("", ""));
                        s.push_str(name_ws);
                        s.push_str(n);
                        s.push(',');
                        write_ws(wb, rest, node, after, host, s);
                        s.push(',');
                        continue;
                    }
                    v => v,
                };
                s.push_str(n);
                s.push(',');
                write(wb, v, host, s);
                s.push(',');
            }
            write(wb, body, host, s);
            s.push(')');
        }
        Node::Lambda(def) => {
            s.push_str("LAMBDA(");
            for (i, p) in def.params.iter().enumerate() {
                if i >= def.required {
                    s.push('[');
                    s.push_str(p);
                    s.push(']');
                } else {
                    s.push_str(p);
                }
                s.push(',');
            }
            write(wb, &def.body, host, s);
            s.push(')');
        }
        Node::Missing | Node::Unwritten => {}
        Node::Unsupported { text, .. } => s.push_str(text),
        Node::Ws {
            before,
            after,
            node,
        } => write_ws(wb, before, node, after, host, s),
        Node::StructRef {
            table,
            implicit,
            spec,
        } => {
            let name = wb
                .model
                .table_display(table)
                .unwrap_or_else(|| table.to_string());

            let whole = spec.cols.is_none() && spec.items == crate::tspec::Items::DATA;
            let single = spec.cols.as_ref().is_some_and(|(a, b)| a == b)
                && !spec.range
                && (spec.items.this_row || spec.items == crate::tspec::Items::DATA)
                && !spec.explicit_data;
            let inside = !whole
                && single
                && wb
                    .model
                    .table_contains(table, host.sheet, host.row, host.col)
                    == Some(true);

            let outside = wb
                .model
                .table_contains(table, host.sheet, host.row, host.col)
                != Some(true);
            s.push_str(&crate::tspec::spec_text(
                (outside || (!*implicit && !inside)).then_some(name.as_str()),
                spec,
            ));
        }
        Node::DeadRef(sheet) => {
            push_sheet_prefix(wb, sheet, s);
            s.push_str("#REF!");
        }
    }
}
