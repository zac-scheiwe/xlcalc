use std::sync::Arc;

use super::{EvalCtx, MAX_CALL_DEPTH};
use xlcalc_core::{Value, XlError};
use xlcalc_fnlib::types::Operand;
use xlcalc_formula::formula::{LambdaDef, Node};

use xlcalc_core::LambdaValue;

#[derive(Debug)]
pub struct Closure {
    pub def: Arc<LambdaDef>,
    pub captured: Vec<Operand>,
}

impl xlcalc_core::LambdaBody for Closure {
    fn arity(&self) -> usize {
        self.def.params.len()
    }

    fn as_any(&self) -> &dyn std::any::Any {
        self
    }
}

impl Closure {
    pub fn of(lam: &LambdaValue) -> &Closure {
        lam.body::<Closure>()
    }
}

pub fn invoke(ctx: &mut EvalCtx, lam: &LambdaValue, args: Vec<Operand>) -> Operand {
    let lam = Closure::of(lam);
    if args.len() < lam.def.required || args.len() > lam.def.params.len() {
        return Operand::err(XlError::VALUE);
    }
    if ctx.depth >= MAX_CALL_DEPTH {
        return Operand::err(XlError::NUM);
    }
    let mut env = Vec::with_capacity(lam.captured.len() + lam.def.params.len());
    env.extend(lam.captured.iter().cloned());
    env.truncate(lam.def.base as usize);
    let n = args.len();
    env.extend(args);
    for _ in n..lam.def.params.len() {
        env.push(Operand::Missing);
    }
    let saved = std::mem::replace(&mut ctx.env, env);
    ctx.depth += 1;
    let was = std::mem::replace(&mut ctx.in_lambda, true);
    let out = ctx.eval(&lam.def.body);
    ctx.in_lambda = was;
    ctx.depth -= 1;
    ctx.env = saved;
    out
}

fn is_bare_name(n: &Node) -> bool {
    let n = match n.unwrap_ws() {
        Node::Unary(_, x) => x.unwrap_ws(),
        n => n,
    };
    matches!(n, Node::Name { sheet: Some(_), .. })
}

fn eval_args(ctx: &mut EvalCtx, args: &[Node]) -> Vec<Operand> {
    args.iter().map(|a| ctx.eval(a)).collect()
}

pub fn call_value(ctx: &mut EvalCtx, f: Value, args: &[Node]) -> Operand {
    match f {
        Value::Lambda(lam) => {
            let args = eval_args(ctx, args);
            invoke(ctx, &lam, args)
        }
        Value::Error(e) => Operand::err(e),

        Value::Array(a) if a.data.len() > 1 => Operand::Val(
            xlcalc_core::Array::new(
                a.rows,
                a.cols,
                vec![Value::Error(XlError::VALUE); a.data.len()],
            )
            .into_value(),
        ),
        _ => Operand::err(XlError::VALUE),
    }
}

pub fn call_named(ctx: &mut EvalCtx, key: &str, args: &[Node]) -> Operand {
    if (key == "IF" || xlcalc_formula::meta::XLM_ONLY.contains(&key))
        && ctx
            .wb
            .model
            .sheet(ctx.host.sheet)
            .is_some_and(|s| s.kind.is_macro())
    {
        let was = std::mem::replace(&mut ctx.xlm_entry, true);
        let ops = eval_args(ctx, args);
        ctx.xlm_entry = was;
        if !matches!(key, "SET.NAME" | "ELSE.IF" | "RETURN") {
            if let Some(e) = ops.iter().zip(args).find_map(|(o, n)| match o {
                Operand::Val(xlcalc_core::Value::Error(e)) if !is_bare_name(n) => Some(*e),
                _ => None,
            }) {
                return Operand::err(e);
            }
        }

        if !was && crate::xlm::INFO_FUNCTIONS.contains(&key) {
            return Operand::Val(crate::xlm::info_call(ctx, key, ops));
        }
        return Operand::Val(xlcalc_core::Value::Bool(false));
    }
    if ctx.wb.model.names.lookup(key, ctx.host.sheet).is_none() {
        if let Some(host) = ctx.wb.calc.function_host.as_deref() {
            if let Some(sig) = host.signature(key) {
                if ctx.wb.bookkeeping() {
                    return Operand::err(XlError::NA);
                }
                return crate::host::call(ctx, host, &sig, key, args);
            }
        }

        let _ = eval_args(ctx, args);
        return Operand::err(XlError::NAME);
    }
    let f = super::refs::eval_name(ctx, key, None);

    if let Operand::Ref(xlcalc_fnlib::types::Reference::Area(a)) = &f {
        if a.rect.rows() == 1
            && a.rect.cols() == 1
            && ctx
                .wb
                .model
                .sheet(a.sheet)
                .is_some_and(|s| s.kind.is_macro())
        {
            if ctx.xlm_entry {
                return Operand::Val(xlcalc_core::Value::Bool(false));
            }
            let target = xlcalc_core::address::CellAddr::new(a.sheet, a.rect.r0, a.rect.c0);
            let ops = args.iter().map(|n| ctx.eval(n)).collect();
            return crate::xlm::call_from_cell(ctx, target, ops);
        }
    }

    if matches!(f, Operand::Ref(_)) {
        return Operand::err(XlError::REF);
    }
    let f = ctx.deref(f);
    call_value(ctx, f, args)
}
