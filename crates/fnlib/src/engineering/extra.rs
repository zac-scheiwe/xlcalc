use super::atp::{self, R};
use super::TRIG_LIMIT;
use crate::args::{check_array_args, is_long_text, num, val, Grid};
use crate::host::Host;
use crate::types::Operand;
use xlcalc_core::x87;
use xlcalc_core::{Value, XlError};

pub fn multinomial(ctx: &mut dyn Host, ops: &[Operand]) -> Operand {
    let r: R<f64> = (|| {
        let mut terms = Vec::new();
        let mut skipped = false;
        let mut negative = false;
        for (i, op) in ops.iter().enumerate() {
            if op.is_missing() {
                if i == 0 {
                    return Err(XlError::NA);
                }
                skipped = true;
                continue;
            }
            if let Operand::Ref(r) = op {
                if let Some(a) = r.single() {
                    if a.rect.is_cell() && matches!(ctx.area_array(a), Value::Blank) {
                        skipped = true;
                        continue;
                    }
                }
            }
            atp::visit_list(ctx, op, |ctx, v| {
                let n = match v {
                    Value::Blank => 0.0,
                    Value::Number(n) => *n,
                    Value::Text(_) => ctx.to_number(v)?,
                    Value::Error(e) => return Err(*e),
                    _ => return Err(XlError::VALUE),
                };
                negative |= n < 0.0;
                terms.push(n.trunc());
                Ok(())
            })?;
        }
        if terms.is_empty() && skipped {
            return Err(XlError::VALUE);
        }
        if negative {
            return Err(XlError::NUM);
        }
        let total: f64 = terms.iter().sum();

        if total > 170.0 {
            return Err(XlError::NUM);
        }

        use xlcalc_core::x87;
        let mut l = 0.0;
        let mut k = 2.0;
        while k <= total {
            l = x87::add(x87::log10(k), l);
            k += 1.0;
        }
        for t in terms.iter().rev() {
            let mut k = 2.0;
            while k <= *t {
                l = x87::add(-x87::log10(k), l);
                k += 1.0;
            }
        }
        let p = x87::exp(x87::mul(l.abs(), x87::ln(10.0)));
        Ok(if l < 0.0 { x87::div(1.0, p) } else { p })
    })();
    Operand::Val(atp::out(r))
}

pub fn seriessum(ctx: &mut dyn Host, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "aaar", |ctx, a, raw| {
        atp::out((|| {
            let x = atp::req_num(ctx, a, 0)?;
            let n = atp::req_num(ctx, a, 1)?;
            let m = atp::req_num(ctx, a, 2)?;
            let coef = raw.get(3).ok_or(XlError::NA)?;
            if coef.is_missing() {
                return Err(XlError::NA);
            }
            let mut vals = Vec::new();
            atp::visit_list(ctx, coef, |_, v| {
                vals.push(v.clone());
                Ok(())
            })?;

            let multi = matches!(coef, Operand::Val(Value::Array(_))) || vals.len() > 1;

            let mut cs: Vec<R<f64>> = Vec::new();
            for v in &vals {
                cs.push(match v {
                    Value::Blank if vals.len() == 1 => Ok(0.0),
                    Value::Blank => continue,
                    Value::Bool(_) => Err(XlError::VALUE),
                    Value::Text(_) if multi => Err(XlError::VALUE),
                    other => ctx.to_number(other),
                });
            }
            let mut sum = 0.0;

            let mut p = n;
            for (i, c) in cs.iter().enumerate() {
                if i > 0 {
                    p = xlcalc_core::x87::add(p, m);
                }
                if x == 0.0 && p <= 0.0 {
                    return Err(cs.iter().find_map(|c| c.err()).unwrap_or(XlError::NUM));
                }
                let c = (*c)?;
                let t = if x < 0.0 && p.fract() != 0.0 {
                    f64::NAN
                } else {
                    xlcalc_core::x87::mul(c, xlcalc_core::xmath::pow(x, p))
                };
                if t.is_infinite() {
                    return Err(XlError::NUM);
                }
                if !t.is_nan() {
                    sum = xlcalc_core::x87::add(sum, t);
                }
            }
            Ok(sum)
        })())
    })
}

#[derive(Clone, Copy)]
pub enum SumKind {
    X2MY2,
    X2PY2,
    XMY2,
}

pub fn sumx(ctx: &mut dyn Host, ops: &[Operand], kind: SumKind) -> Operand {
    let r: R<f64> = (|| {
        check_array_args(ctx, &[&ops[0], &ops[1]])?;
        let gx = Grid::from_operand(&ops[0])?.to_array(ctx);
        let gy = Grid::from_operand(&ops[1])?.to_array(ctx);
        if gx.len() != gy.len() {
            return Err(XlError::NA);
        }
        let mut sum = 0.0;

        let (mut any_x, mut any_y) = (false, false);

        let mut deferred: Option<XlError> = None;

        let elem_err = |e: XlError| {
            if matches!(e, XlError::SPILL | XlError::CALC) {
                XlError::VALUE
            } else {
                e
            }
        };
        for (x, y) in gx.data.iter().zip(gy.data.iter()) {
            if let Value::Error(e) = x {
                return Err(elem_err(*e));
            }

            if is_long_text(x) || is_long_text(y) {
                deferred.get_or_insert(XlError::NUM);
            }
            if let Value::Error(e) = y {
                deferred.get_or_insert(elem_err(*e));
                continue;
            }
            any_x |= matches!(x, Value::Number(_));
            any_y |= matches!(y, Value::Number(_));
            let (Value::Number(x), Value::Number(y)) = (x, y) else {
                continue;
            };

            let (x, y) = (*x, *y);
            sum = x87::add(
                sum,
                match kind {
                    SumKind::X2MY2 => x87::sub(x87::mul(x, x), x87::mul(y, y)),
                    SumKind::X2PY2 => x87::add(x87::mul(x, x), x87::mul(y, y)),
                    SumKind::XMY2 => {
                        let d = x87::sub(x, y);
                        x87::mul(d, d)
                    }
                },
            );
        }
        if let Some(e) = deferred {
            return Err(e);
        }
        if !(any_x && any_y) {
            return Err(XlError::DIV0);
        }
        Ok(sum)
    })();
    Operand::Val(atp::out(r))
}

const INT_LIMIT: f64 = 2_147_483_647.0;

pub fn combina(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let n = num(ctx, &a[0])?.trunc() + 0.0;
        let k_raw = num(ctx, &a[1])?;
        let k = k_raw.trunc() + 0.0;
        if n == 0.0 {
            return if k == 0.0 {
                Ok(Value::Number(1.0))
            } else {
                Err(XlError::NUM)
            };
        }
        let x = n - 1.0;
        if !(0.0..INT_LIMIT).contains(&x) || k_raw < 0.0 {
            return Err(XlError::NUM);
        }
        let nn = x + k;
        if !(0.0..INT_LIMIT).contains(&nn) {
            return Err(XlError::NUM);
        }
        if k == 0.0 {
            return Ok(Value::Number(1.0));
        }
        Ok(Value::num(crate::mathk::xl_combin(nn, k)))
    })())
}

pub fn permutationa(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let n_raw = num(ctx, &a[0])?;
        let k = num(ctx, &a[1])?.trunc() + 0.0;
        if n_raw < 0.0 || k < 0.0 || n_raw >= INT_LIMIT || k >= INT_LIMIT {
            return Err(XlError::NUM);
        }
        let n = n_raw.trunc();
        if n == 0.0 && k == 0.0 {
            return Ok(Value::Number(1.0));
        }
        Ok(Value::num(xlcalc_core::xmath::pow(n, k)))
    })())
}

fn trig_arg(ctx: &dyn Host, a: &[Value]) -> R<f64> {
    let x = num(ctx, &a[0])?;
    if x.abs() >= TRIG_LIMIT {
        return Err(XlError::NUM);
    }
    Ok(x)
}

fn recip(d: f64) -> R<f64> {
    if d == 0.0 {
        Err(XlError::DIV0)
    } else {
        Ok(xlcalc_core::x87::div(1.0, d))
    }
}

pub fn cot(ctx: &mut dyn Host, a: &[Value]) -> Value {
    atp::out(trig_arg(ctx, a).and_then(|x| {
        if x == 0.0 {
            Err(XlError::DIV0)
        } else {
            recip(xlcalc_core::x87::tan(x))
        }
    }))
}

pub fn csc(ctx: &mut dyn Host, a: &[Value]) -> Value {
    atp::out(trig_arg(ctx, a).and_then(|x| recip(xlcalc_core::x87::sin(x))))
}

pub fn sec(ctx: &mut dyn Host, a: &[Value]) -> Value {
    atp::out(trig_arg(ctx, a).and_then(|x| recip(xlcalc_core::x87::cos(x))))
}

pub fn coth(ctx: &mut dyn Host, a: &[Value]) -> Value {
    atp::out(
        num(ctx, &a[0]).and_then(|x| match xlcalc_core::xmath::tanh(x) {
            0.0 => Err(XlError::DIV0),
            t => Ok(xlcalc_core::x87::div(1.0, t)),
        }),
    )
}

pub fn csch(ctx: &mut dyn Host, a: &[Value]) -> Value {
    atp::out(num(ctx, &a[0]).and_then(|x| recip(xlcalc_core::xmath::sinh(x))))
}

pub fn sech(ctx: &mut dyn Host, a: &[Value]) -> Value {
    atp::out(num(ctx, &a[0]).and_then(|x| recip(xlcalc_core::xmath::cosh(x))))
}

pub fn acot(ctx: &mut dyn Host, a: &[Value]) -> Value {
    atp::out(num(ctx, &a[0]).map(|x| {
        if x == 0.0 {
            std::f64::consts::FRAC_PI_2
        } else if x > 0.0 {
            xlcalc_core::x87::atan(xlcalc_core::x87::div(1.0, x))
        } else {
            xlcalc_core::x87::add(
                std::f64::consts::PI,
                xlcalc_core::x87::atan(xlcalc_core::x87::div(1.0, x)),
            )
        }
    }))
}

fn acoth_abs(x: f64) -> f64 {
    use xlcalc_core::x87;
    if x < 3.69662725 {
        return x87::div(x87::ln(x87::div(x87::add(x, 1.0), x87::sub(x, 1.0))), 2.0);
    }
    let x2 = x87::mul(x, x);
    let (mut s, mut p, mut k) = (x87::div(1.0, x), x, 3.0);
    loop {
        p = x87::mul(p, x2);
        let t = x87::div(1.0, x87::mul(p, k));
        let n = x87::add(s, t);
        if n == s {
            return s;
        }
        s = n;
        k += 2.0;
    }
}

pub fn acoth(ctx: &mut dyn Host, a: &[Value]) -> Value {
    atp::out(num(ctx, &a[0]).and_then(|x| {
        if x.abs() <= 1.0 {
            Err(XlError::NUM)
        } else {
            let r = acoth_abs(x.abs());
            Ok(if x < 0.0 { -r } else { r })
        }
    }))
}
