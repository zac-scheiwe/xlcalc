use crate::args::*;
use crate::def::{args, scalar, KDef as FnDef};
use crate::host::Host;
use crate::types::Operand;
use xlcalc_core::datetime::{self as dt, DateSystem};
use xlcalc_core::{Value, XlError};

pub const DEFS: &[FnDef] = &[
    scalar("DATE", 3, 3, date),
    scalar("TIME", 3, 3, time),
    scalar("YEAR", 1, 1, |c, a| ymd_part(c, a, 0)),
    scalar("MONTH", 1, 1, |c, a| ymd_part(c, a, 1)),
    scalar("DAY", 1, 1, |c, a| ymd_part(c, a, 2)),
    scalar("HOUR", 1, 1, |c, a| hms_part(c, a, 0)),
    scalar("MINUTE", 1, 1, |c, a| hms_part(c, a, 1)),
    scalar("SECOND", 1, 1, |c, a| hms_part(c, a, 2)),
    scalar("WEEKDAY", 1, 2, weekday),
    scalar("DATEVALUE", 1, 1, datevalue),
    scalar("TIMEVALUE", 1, 1, timevalue),
    args("EDATE", 2, 2, "R", |c, o| edate_call(c, o, false)),
    args("EOMONTH", 2, 2, "R", |c, o| edate_call(c, o, true)),
    scalar("DAYS", 2, 2, days),
    scalar("TODAY", 0, 0, |c, _| Value::Number(c.now().floor())),
    scalar("NOW", 0, 0, |c, _| Value::Number(c.now())),
];

fn sys(ctx: &dyn Host) -> DateSystem {
    ctx.date_system()
}

pub fn serial_arg(ctx: &dyn Host, v: &Value) -> R<f64> {
    let n = ctx.to_number(v)?;
    if n < 0.0 || n + 0.5 / 86_400.0 >= sys(ctx).max_serial() + 1.0 {
        return Err(XlError::NUM);
    }
    Ok(n)
}

fn date(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let y = num(ctx, &a[0])?;
        let m = num(ctx, &a[1])?;
        let d = num(ctx, &a[2])?;
        dt::date_serial(sys(ctx), y, m, d)
            .map(Value::Number)
            .ok_or(XlError::NUM)
    })())
}

fn time(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let h = num(ctx, &a[0])?;
        let m = num(ctx, &a[1])?;
        let s = num(ctx, &a[2])?;
        if [h, m, s]
            .iter()
            .any(|&x| !(-32768.0..=32767.0).contains(&x))
        {
            return Err(XlError::NUM);
        }
        dt::time_fraction(h, m, s)
            .map(Value::Number)
            .ok_or(XlError::NUM)
    })())
}

fn ymd_part(ctx: &mut dyn Host, a: &[Value], which: usize) -> Value {
    val((|| {
        let s = serial_arg(ctx, &a[0])?;
        let (y, m, d) = dt::ymd_from_serial(sys(ctx), dt::split_serial(s).0);
        Ok(Value::Number(match which {
            0 => y as f64,
            1 => m as f64,
            _ => d as f64,
        }))
    })())
}

fn hms_part(ctx: &mut dyn Host, a: &[Value], which: usize) -> Value {
    val((|| {
        let s = serial_arg(ctx, &a[0])?;
        let (_, h, m, sec, _) = dt::split_serial(s);
        Ok(Value::Number(match which {
            0 => h,
            1 => m,
            _ => sec,
        } as f64))
    })())
}

fn weekday(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let n0 = ctx.to_number(&a[0])?;
        let ty = ifuzz(opt_num(ctx, a, 1, 1.0)?) as i64;
        let s = dt::split_serial(serial_arg(ctx, &Value::Number(n0))?).0;
        let wd = dt::weekday_from_serial(sys(ctx), s) as i64;
        let r = match ty {
            1 | 17 => wd + 1,
            2 | 11 => (wd + 6) % 7 + 1,
            3 => (wd + 6) % 7,
            12..=16 => {
                let first = ty - 10;
                (wd - first).rem_euclid(7) + 1
            }
            _ => return Err(XlError::NUM),
        };
        Ok(Value::Number(r as f64))
    })())
}

fn datevalue(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let p = crate::coerce::parse_number_text(&s, ctx.parse_env()).ok_or(XlError::VALUE)?;
        match p.kind {
            crate::coerce::NumberKind::Date
            | crate::coerce::NumberKind::DateTime
            | crate::coerce::NumberKind::Time { .. } => Ok(Value::Number(p.value.floor())),
            _ => Err(XlError::VALUE),
        }
    })())
}

fn timevalue(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let p = crate::coerce::parse_number_text(&s, ctx.parse_env()).ok_or(XlError::VALUE)?;
        match p.kind {
            crate::coerce::NumberKind::Time { .. }
            | crate::coerce::NumberKind::DateTime
            | crate::coerce::NumberKind::Date => Ok(Value::Number(p.value - p.value.floor())),
            _ => Err(XlError::VALUE),
        }
    })())
}

fn edate_call(ctx: &mut dyn Host, ops: &[Operand], end_of_month: bool) -> Operand {
    super::engineering::atp::call(ctx, ops, "bb", |ctx, a, _| {
        val((|| {
            let shift = a[0].as_ref().map_or(0.0, |v| ctx.atp_text_shift(v));
            let s = super::engineering::atp::req_num(ctx, a, 0)? - shift;

            if s + shift < 0.0 || s + shift >= sys(ctx).max_serial() + 1.0 {
                return Err(XlError::NUM);
            }
            let m = super::engineering::atp::req_num(ctx, a, 1)?;
            edate(ctx, s, shift, m, end_of_month)
        })())
    })
}

fn edate(ctx: &mut dyn Host, s: f64, shift: f64, months: f64, end_of_month: bool) -> R<Value> {
    {
        if s + shift < 0.0 || s + shift >= sys(ctx).max_serial() + 1.0 {
            return Err(XlError::NUM);
        }

        let csys = if shift != 0.0 {
            DateSystem::D1900
        } else {
            sys(ctx)
        };
        let s = (s + shift).floor() as i64;
        let months = months.trunc() as i64;
        let (y, m, d) = dt::ymd_from_serial(csys, s);

        let total = (y * 12 + (m as i64 - 1))
            .checked_add(months)
            .ok_or(XlError::NUM)?;
        let (ny, nm) = (total.div_euclid(12), (total.rem_euclid(12) + 1) as u32);

        let first_year = if csys == DateSystem::D1900Gregorian {
            1899
        } else {
            1900
        };
        if !(first_year..=9999).contains(&ny) {
            return Err(XlError::NUM);
        }
        let dim = dt::days_in_month(ny, nm);
        let nd = if end_of_month { dim } else { d.min(dim) };
        let mut r = dt::serial_from_ymd(csys, ny, nm as i64, nd as i64);

        if !end_of_month && csys == DateSystem::D1900 && d == 0 && (ny, nm) == (1900, 3) {
            r = 60;
        }

        if r < 0 && matches!(sys(ctx), DateSystem::D1900 | DateSystem::D1900Gregorian) {
            return Err(XlError::NUM);
        }
        Ok(Value::Number(r as f64 - shift))
    }
}

fn days(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        for v in a {
            if let Value::Error(e) = v {
                return Err(*e);
            }
        }

        let lim = sys(ctx).max_serial() + 1.0;
        let get = |v: &Value| -> R<f64> {
            let n = ctx.to_number(v)?;
            if n < 0.0 || n >= lim {
                return Err(XlError::NUM);
            }
            Ok(n.floor())
        };
        let e = get(&a[0])?;
        let s = get(&a[1])?;
        Ok(Value::Number(e - s))
    })())
}
