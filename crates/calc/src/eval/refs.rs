use super::EvalCtx;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::{Value, XlError};
use xlcalc_fnlib::types::{Area, Operand, Reference};
use xlcalc_formula::formula::{CRef, SheetRef};
use xlcalc_model::workbook::Entry;
use xlcalc_parser::ast::BinOp;

pub fn resolve_rect(cref: &CRef, host: CellAddr, wrap: bool) -> Option<Rect> {
    let row = |rc: xlcalc_formula::formula::Rc| rc.resolve(host.row, MAX_ROWS, wrap);
    let col = |rc: xlcalc_formula::formula::Rc| rc.resolve(host.col, MAX_COLS, wrap);
    Some(match *cref {
        CRef::Cell { row: r, col: c } => Rect::cell(row(r)?, col(c)?),
        CRef::Area { r0, c0, r1, c1 } => Rect::new(row(r0)?, col(c0)?, row(r1)?, col(c1)?),
        CRef::Cols { c0, c1 } => Rect::new(0, col(c0)?, MAX_ROWS - 1, col(c1)?),
        CRef::Rows { r0, r1 } => Rect::new(row(r0)?, 0, row(r1)?, MAX_COLS - 1),
    })
}

pub fn resolve_sheets(ctx: &EvalCtx, sheet: &SheetRef) -> Vec<SheetId> {
    let wb = ctx.wb;
    match sheet {
        SheetRef::Current | SheetRef::Own => vec![ctx.host.sheet],
        SheetRef::Sheet(id) => {
            if wb.model.sheet(*id).is_some() {
                vec![*id]
            } else {
                vec![]
            }
        }
        SheetRef::Span(a, b) => {
            if a.0 >= xlcalc_formula::formula::EXT_BASE {
                wb.model.ext_span(*a, *b)
            } else {
                match (wb.model.sheet_position(*a), wb.model.sheet_position(*b)) {
                    (Some(x), Some(y)) => {
                        let (lo, hi) = (x.min(y), x.max(y));
                        (lo..=hi).map(|i| wb.model.sheet_at(i).id).collect()
                    }
                    _ => vec![],
                }
            }
        }
        SheetRef::Missing(_) => vec![],
    }
}

pub fn resolve(ctx: &mut EvalCtx, sheet: &SheetRef, cref: &CRef) -> Operand {
    let Some(rect) = resolve_rect(cref, ctx.host, ctx.wrap) else {
        return Operand::err(XlError::REF);
    };

    match sheet {
        SheetRef::Current | SheetRef::Own => {
            return Operand::Ref(Reference::Area(Area {
                sheet: ctx.host.sheet,
                rect,
            }));
        }
        SheetRef::Sheet(id) if ctx.wb.model.sheet(*id).is_some() => {
            return Operand::Ref(Reference::Area(Area { sheet: *id, rect }));
        }
        _ => {}
    }
    let sheets = resolve_sheets(ctx, sheet);
    match sheets.len() {
        0 if matches!(sheet, SheetRef::Sheet(_) | SheetRef::Span(..)) => Operand::err(XlError::REF),

        0 if matches!(sheet, SheetRef::Missing(n) if n.starts_with('\u{3}')) => {
            Operand::err(XlError::NAME)
        }

        0 => {
            let n = rect.cell_count() as usize;
            if n > 1 && n <= MATERIALISE_MAX {
                let (rows, cols) = (rect.rows(), rect.cols());
                Operand::Val(
                    xlcalc_core::Array::new(rows, cols, vec![Value::Error(XlError::REF); n])
                        .into_value(),
                )
            } else if moper_alloc_fails(&rect) && ctx.eval_depth == 0 {
                Operand::Val(Value::Number(0.0))
            } else if n > MATERIALISE_MAX && ctx.eval_depth == 0 {
                Operand::err(XlError::SPILL)
            } else {
                Operand::err(XlError::REF)
            }
        }
        1 => Operand::Ref(Reference::Area(Area {
            sheet: sheets[0],
            rect,
        })),
        _ => Operand::Ref(Reference::Span(
            sheets
                .into_iter()
                .map(|s| Area { sheet: s, rect })
                .collect(),
        )),
    }
}

pub fn name_fast(
    wb: crate::host::BookRef<'_>,
    formula: &xlcalc_formula::formula::Formula,
    host: SheetId,
    key: &xlcalc_core::Text,
) -> xlcalc_formula::formula::NameFast {
    use xlcalc_formula::formula::{NameFast, Node};
    if wb.calc.options.no_name_fast {
        return NameFast::Slow;
    }
    let names = &wb.model.names;
    let stamp = (names as *const _ as usize, names.epoch(), host);
    let r = formula.name_fast(stamp, key, || {
        let Some(def) = names.lookup(key, host) else {
            return NameFast::Slow;
        };
        let nkey = xlcalc_core::Text::from(xlcalc_core::text::name_key(&def.name));
        if def
            .scope
            .is_some_and(|s| names.copy_stale.contains_key(&(s, nkey.clone())))
            || names.macro_type(&nkey, def.scope).is_some()
        {
            return NameFast::Slow;
        }
        match &def.formula.root {
            Node::Lit(Value::Number(x)) => NameFast::Num(*x),
            Node::Ref(SheetRef::Sheet(id), cref)
                if id.0 < xlcalc_formula::formula::EXT_BASE
                    && match cref {
                        CRef::Cell { row, col } => row.abs && col.abs,
                        CRef::Area { r0, c0, r1, c1 } => r0.abs && c0.abs && r1.abs && c1.abs,
                        _ => false,
                    } =>
            {
                match resolve_rect(cref, CellAddr::new(*id, 0, 0), true) {
                    Some(rect) => NameFast::Ref(*id, rect),
                    None => NameFast::Slow,
                }
            }
            _ => NameFast::Slow,
        }
    });
    match r {
        NameFast::Ref(id, _) if wb.model.sheet(id).is_none() => NameFast::Slow,
        r => r,
    }
}

pub fn eval_name_fast(ctx: &mut EvalCtx, key: &xlcalc_core::Text) -> Option<Operand> {
    use xlcalc_formula::formula::NameFast;
    if ctx.xlm_vars.is_some() || ctx.name_scope.is_some() || ctx.depth > 64 || ctx.interrupted() {
        return None;
    }
    let fid = ctx.host_formula()?;
    let wb = ctx.wb;
    match name_fast(wb, &wb.model.formula(fid).formula, ctx.host.sheet, key) {
        NameFast::Num(x) => Some(Operand::Val(Value::Number(x))),
        NameFast::Ref(sheet, rect) => {
            let out = Operand::Ref(Reference::Area(Area { sheet, rect }));
            if ctx.node_cls != super::classes::Class::Val {
                return Some(out);
            }
            Some(match ctx.block_element() {
                Some(at) => super::element_of(out, at),
                None => implicit_intersection(ctx, out),
            })
        }
        NameFast::Slow => None,
    }
}

pub fn eval_name(ctx: &mut EvalCtx, key: &str, sheet: Option<&SheetRef>) -> Operand {
    if sheet.is_none() {
        if let Some(v) = ctx
            .xlm_vars
            .as_ref()
            .and_then(|v| v.get(&(ctx.host.sheet, key.into())))
        {
            return v.clone();
        }
    }
    if let Some(r) = sheet.and_then(|s| ctx.wb.model.ext_name_lookup(s, key)) {
        return match r {
            Ok((id, rect)) => Operand::Ref(Reference::Area(Area { sheet: id, rect })),
            Err(()) => Operand::err(XlError::NAME),
        };
    }
    let scope = match sheet {
        None => Some(ctx.host.sheet),

        Some(SheetRef::Sheet(id)) if ctx.wb.model.sheet(*id).is_none() => None,

        Some(SheetRef::Missing(_)) => return Operand::err(XlError::NAME),
        Some(s) => match resolve_sheets(ctx, s).as_slice() {
            [id] => Some(*id),
            _ => return Operand::err(XlError::REF),
        },
    };
    let wb = ctx.wb;
    let def = match sheet {
        Some(_) if scope.is_some_and(|s| wb.model.names.was_deleted(key, s)) => {
            wb.model.names.get(key, scope)
        }
        Some(_) => wb
            .model
            .names
            .get(key, scope)
            .or_else(|| wb.model.names.get(key, None)),

        None => match ctx.name_scope {
            Some(Some(sid))
                if ctx
                    .name_key
                    .as_ref()
                    .is_some_and(|n| wb.model.names.bound_global(sid, n, key)) =>
            {
                wb.model.names.get(key, None)
            }
            Some(Some(sid)) => wb.model.names.lookup(key, sid),
            Some(None) => wb.model.names.get(key, None),
            None => wb.model.names.lookup(key, ctx.host.sheet),
        },
    };
    let Some(def) = def else {
        return Operand::err(if sheet.is_some() && scope.is_none() {
            XlError::REF
        } else {
            XlError::NAME
        });
    };
    if ctx.depth > 64 {
        return Operand::err(XlError::NAME);
    }
    let formula = &def.formula;
    let env = std::mem::take(&mut ctx.env);
    let wrap = std::mem::replace(&mut ctx.wrap, true);
    ctx.depth += 1;
    let outer = ctx.name_scope.replace(def.scope);
    let outer_key = ctx
        .name_key
        .replace(xlcalc_core::Text::from(xlcalc_core::text::name_key(
            &def.name,
        )));
    ctx.enter_name_table(formula);
    let saved_root = ctx
        .frame_root
        .replace((first_token(&formula.root), ctx.node_cls));
    let out = ctx.eval(&formula.root);
    ctx.frame_root = saved_root;
    ctx.name_key = outer_key;
    ctx.name_scope = outer;
    ctx.depth -= 1;
    ctx.wrap = wrap;
    ctx.env = env;
    out
}

fn first_token(root: &xlcalc_formula::formula::Node) -> usize {
    use xlcalc_formula::formula::Node;
    let mut first = None;
    xlcalc_formula::formula::walk(root, &mut |n| {
        let leaf = match n {
            Node::Func { args, .. } | Node::NamedCall { args, .. } => args.is_empty(),
            Node::Unary(..)
            | Node::Percent(_)
            | Node::Spill(_)
            | Node::Paren(_)
            | Node::Ws { .. }
            | Node::Binary(..)
            | Node::Call { .. }
            | Node::Let { .. }
            | Node::Lambda(_) => false,
            _ => true,
        };
        if leaf && first.is_none() {
            first = Some(n as *const Node as usize);
        }
    });
    first.unwrap_or(0)
}

pub fn struct_rect(
    wb: crate::host::BookRef<'_>,
    table: &str,
    spec: &xlcalc_formula::tspec::Spec,
    host: CellAddr,
) -> Result<Area, XlError> {
    let t = wb.model.table_by_name(table).ok_or(XlError::REF)?;
    let cols = match &spec.cols {
        Some((a, b)) => Some((
            t.column_index(a).ok_or(XlError::REF)?,
            t.column_index(b).ok_or(XlError::REF)?,
        )),
        None => None,
    };
    match t.resolve(spec.items, cols, host.row) {
        None => Err(XlError::REF),
        Some(Err(())) => Err(XlError::VALUE),
        Some(Ok(rect)) => Ok(Area {
            sheet: t.sheet,
            rect,
        }),
    }
}

pub fn struct_ref(ctx: &mut EvalCtx, table: &str, spec: &xlcalc_formula::tspec::Spec) -> Operand {
    match struct_rect(ctx.wb, table, spec, ctx.host) {
        Ok(a) => Operand::Ref(Reference::Area(a)),
        Err(e) => Operand::err(e),
    }
}

pub fn implicit_intersection(ctx: &mut EvalCtx, v: Operand) -> Operand {
    match v {
        Operand::Ref(r) => {
            let Some(a) = r.single() else {
                if r.is_span() {
                    return Operand::err(XlError::REF);
                }
                return Operand::err(XlError::VALUE);
            };
            let rect = a.rect;
            if rect.is_cell() {
                return Operand::Ref(r);
            }
            let row = if rect.rows() == 1 {
                rect.r0
            } else if (rect.r0..=rect.r1).contains(&ctx.host.row) {
                ctx.host.row
            } else {
                return Operand::err(XlError::VALUE);
            };
            let col = if rect.cols() == 1 {
                rect.c0
            } else if (rect.c0..=rect.c1).contains(&ctx.host.col) {
                ctx.host.col
            } else {
                return Operand::err(XlError::VALUE);
            };
            Operand::Ref(Reference::Area(Area::cell(a.sheet, row, col)))
        }
        Operand::Val(Value::Array(a)) => Operand::Val(a.data[0].clone()),
        other => other,
    }
}

pub fn spill_ref(ctx: &mut EvalCtx, v: Operand) -> Operand {
    let Operand::Ref(r) = v else {
        return match v {
            Operand::Val(Value::Error(e)) => Operand::err(e),

            Operand::Val(Value::Array(a)) if a.data.len() > 1 => Operand::Val(
                xlcalc_core::Array::new(
                    a.rows,
                    a.cols,
                    vec![Value::Error(XlError::VALUE); a.data.len()],
                )
                .into_value(),
            ),
            _ => Operand::err(XlError::VALUE),
        };
    };
    let Some(a) = r.single() else {
        return Operand::err(XlError::REF);
    };

    if a.rect.r0 != a.rect.r1 || a.rect.c0 != a.rect.c1 {
        return Operand::err(XlError::REF);
    }
    let (sheet, row, col) = (a.sheet, a.rect.r0, a.rect.c0);
    let wb = ctx.wb;
    let Some(sh) = wb.model.sheet(sheet) else {
        return Operand::err(XlError::REF);
    };
    let Some(Entry::Formula(fid)) = sh.cells.get(row, col) else {
        return Operand::err(XlError::REF);
    };
    let fid = *fid;

    let _ = ctx.formula_value(fid, row, col);
    if ctx.interrupted() {
        return Operand::err(XlError::CALC);
    }
    let f = wb.model.formula(fid);
    match f.spill {
        Some(rect) => Operand::Ref(Reference::Area(Area { sheet, rect })),

        None => Operand::Ref(Reference::Area(Area::cell(sheet, row, col))),
    }
}

pub fn ref_op(_ctx: &mut EvalCtx, op: BinOp, l: Operand, r: Operand) -> Operand {
    let (a, b) = match (l, r) {
        (Operand::Ref(a), Operand::Ref(b)) => (a, b),
        (Operand::Val(Value::Error(e)), _) | (_, Operand::Val(Value::Error(e))) => {
            return Operand::err(e)
        }
        _ => return Operand::err(XlError::VALUE),
    };
    let sheet = a.areas()[0].sheet;
    if a.areas().iter().chain(b.areas()).any(|x| x.sheet != sheet) {
        return Operand::err(XlError::VALUE);
    }
    match op {
        BinOp::Range => {
            let mut bound = a.areas()[0].rect;
            for x in a.areas().iter().chain(b.areas()) {
                bound = bound.union_bounds(&x.rect);
            }
            Operand::Ref(Reference::Area(Area { sheet, rect: bound }))
        }
        BinOp::Intersect => {
            let mut out = Vec::new();
            for x in a.areas() {
                for y in b.areas() {
                    if let Some(i) = x.rect.intersection(&y.rect) {
                        out.push(Area { sheet, rect: i });
                    }
                }
            }
            if out.is_empty() {
                Operand::err(XlError::NULL)
            } else {
                Operand::Ref(Reference::from_areas(out))
            }
        }
        BinOp::Union => {
            let out: Vec<Area> = a.areas().iter().chain(b.areas()).copied().collect();
            Operand::Ref(Reference::from_areas(out))
        }
        _ => Operand::err(XlError::VALUE),
    }
}

pub const MATERIALISE_MAX: usize = 2_097_152;

pub const GHOST_SHEET: SheetId = SheetId(u32::MAX);

pub fn moper_alloc_fails(rect: &Rect) -> bool {
    let (rows, cols) = (rect.rows() as u64, rect.cols() as u64);
    if rows > 0x100000 || cols > 0x100000 {
        return true;
    }
    value_block_fails(rows * cols)
}

pub fn value_block_fails(n: u64) -> bool {
    n >= 1 << 32 || n.saturating_sub(1) * 0x28 + 0x2c >= 1 << 32
}

pub fn is_huge_missing_root(
    wb: crate::host::BookRef<'_>,
    fid: xlcalc_model::workbook::FormulaId,
) -> bool {
    use xlcalc_formula::formula::Node;
    fn walk(n: &Node, host: xlcalc_core::address::CellAddr) -> bool {
        match n {
            Node::Ref(SheetRef::Missing(name), cref) => {
                !name.starts_with('\u{3}')
                    && resolve_rect(cref, host, false).is_some_and(|r| moper_alloc_fails(&r))
            }
            Node::Unary(_, a) | Node::Percent(a) | Node::Paren(a) => walk(a, host),
            Node::Binary(op, a, b) => {
                !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union)
                    && (walk(a, host) || walk(b, host))
            }
            _ => false,
        }
    }
    let f = wb.model.formula(fid);
    f.formula.huge_candidate() && walk(&f.formula.root, f.addr)
}
