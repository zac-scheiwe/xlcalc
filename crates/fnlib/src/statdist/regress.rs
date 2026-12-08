use super::*;
use xlcalc_core::x87;
use xlcalc_core::Array;

fn numeric_grid(ctx: &mut dyn Host, op: &Operand) -> R<(usize, usize, Vec<f64>)> {
    let (r, c, vals) = grid_values(ctx, op)?;
    let mut out = Vec::with_capacity(vals.len());
    for v in vals {
        match v {
            Value::Number(n) => out.push(n),
            Value::Error(e) => return Err(e),
            _ => return Err(XlError::VALUE),
        }
    }
    Ok((r as usize, c as usize, out))
}

struct Design {
    row: bool,

    dims: (usize, usize),
    y: Vec<f64>,

    x: Vec<Vec<f64>>,
}

fn present(o: Option<&Operand>) -> Option<&Operand> {
    match o {
        None | Some(Operand::Missing) => None,
        Some(op) => Some(op),
    }
}

fn to_numbers(vals: Vec<Value>) -> R<Vec<f64>> {
    vals.into_iter()
        .map(|v| match v {
            Value::Number(n) => Ok(n),
            _ => Err(XlError::VALUE),
        })
        .collect()
}

fn y_numbers(vals: Vec<Value>, log: bool) -> R<Vec<f64>> {
    vals.into_iter()
        .map(|v| match v {
            Value::Number(n) if log && n <= 0.0 => Err(XlError::NUM),
            Value::Number(n) => Ok(n),
            _ => Err(XlError::VALUE),
        })
        .collect()
}

fn design(
    ctx: &mut dyn Host,
    yo: &Operand,
    xo: Option<&Operand>,
    flags: Option<XlError>,
    log: bool,
) -> R<Design> {
    let (ry, cy, yv) = grid_values(ctx, yo)?;
    let (ry, cy) = (ry as usize, cy as usize);
    let n = yv.len();
    let row = ry == 1 && cy > 1;
    let Some(xo) = xo else {
        if let Some(e) = flags {
            return Err(e);
        }
        let y = y_numbers(yv, log)?;
        return Ok(Design {
            row,
            dims: (ry, cy),
            y,
            x: vec![(1..=n).map(|i| i as f64).collect()],
        });
    };
    let (rx, cx, xv) = grid_values(ctx, xo)?;

    if let Some(e) = flags {
        return Err(e);
    }
    let (rx, cx) = (rx as usize, cx as usize);
    let same = rx == ry && cx == cy;
    let by_col = cy == 1 && rx == n;
    let by_row = ry == 1 && cx == n;
    if !(same || by_col || by_row) {
        return Err(XlError::REF);
    }

    let row = row || (n == 1 && !same && by_row && rx > 1);
    let xv = to_numbers(xv)?;
    let y = y_numbers(yv, log)?;
    let x = if same {
        vec![xv]
    } else if by_col {
        (0..cx)
            .map(|j| (0..n).map(|i| xv[i * cx + j]).collect())
            .collect()
    } else {
        (0..rx)
            .map(|j| (0..n).map(|i| xv[j * cx + i]).collect())
            .collect()
    };
    Ok(Design {
        row,
        dims: (ry, cy),
        y,
        x,
    })
}

struct Fit {
    m: Vec<f64>,
    b: f64,

    se_m: Vec<f64>,
    se_b: Option<f64>,
    r2: f64,
    se_y: f64,
    f: f64,
    df: f64,
    ss_reg: f64,
    ss_resid: f64,
}

const COLLINEAR_EPS: f64 = 4.547473508864641e-13;

mod arith {
    use xlcalc_core::x87;
    fn z(v: f64) -> f64 {
        if v.is_finite() {
            v
        } else {
            0.0
        }
    }
    pub fn add(a: f64, b: f64) -> f64 {
        z(x87::add(a, b))
    }
    pub fn sub(a: f64, b: f64) -> f64 {
        z(x87::sub(a, b))
    }
    pub fn mul(a: f64, b: f64) -> f64 {
        z(x87::mul(a, b))
    }
    pub fn div(a: f64, b: f64) -> f64 {
        if b.abs() < f64::MIN_POSITIVE {
            return 0.0;
        }
        z(x87::div(a, b))
    }
}

fn fit(d: &Design, constant: bool) -> R<Fit> {
    let n = d.y.len();
    let k = d.x.len();
    let nf = n as f64;
    let mean = |v: &[f64]| {
        let mut s = 0.0;
        for &t in v {
            s = arith::add(s, t);
        }
        arith::div(s, nf)
    };
    let xbar: Vec<f64> = d.x.iter().map(|c| mean(c)).collect();
    let ybar = mean(&d.y);

    let centred = |c: &[f64], m: f64| {
        let mut out = Vec::with_capacity(c.len());
        let mut s = 0.0;
        for &t in c {
            let u = arith::sub(t, m);
            out.push(u);
            s = arith::add(s, arith::mul(u, u));
        }
        (out, s)
    };
    let mut cols: Vec<Vec<f64>> = Vec::with_capacity(k + 1);
    let mut orig: Vec<f64> = Vec::with_capacity(k + 1);
    for (c, &m) in d.x.iter().zip(&xbar) {
        let (col, s) = centred(c, if constant { m } else { 0.0 });
        cols.push(col);
        orig.push(s);
    }
    if constant {
        cols.push(vec![1.0; n]);
        orig.push(nf);
    }
    let yc = if constant { ybar } else { 0.0 };
    let (mut qty, ss_total) = centred(&d.y, yc);
    let mut down = orig.clone();

    let ncols = cols.len();
    let mut perm: Vec<usize> = (0..ncols).collect();
    let mut rdiag: Vec<f64> = Vec::new();
    let mut steps = 0usize;
    while steps < ncols && steps < n {
        let kk = steps;
        let pos = if constant && kk == 0 {
            ncols - 1
        } else {
            let mut best = kk;
            for p in kk + 1..ncols {
                if arith::sub(down[perm[p]], down[perm[best]]) > 0.0 {
                    best = p;
                }
            }
            let j = perm[best];
            if down[j] < arith::mul(orig[j], COLLINEAR_EPS) {
                break;
            }
            best
        };
        perm.swap(kk, pos);
        let pj = perm[kk];

        let ones = constant && kk == 0;

        let piv = std::mem::take(&mut cols[pj]);
        let (sk, sk1) = if ones {
            (nf, nf - 1.0)
        } else {
            let mut sk = arith::add(0.0, arith::mul(piv[kk], piv[kk]));
            let mut sk1 = 0.0;
            for &t in &piv[kk + 1..] {
                let p = arith::mul(t, t);
                sk = arith::add(sk, p);
                sk1 = arith::add(sk1, p);
            }
            (sk, sk1)
        };
        let norm = x87::sqrt(sk);
        let a = piv[kk];
        let rest: Vec<usize> = perm[kk + 1..].to_vec();
        let vk = if a > 0.0 {
            arith::add(a, norm)
        } else {
            arith::sub(a, norm)
        };
        let vtv = arith::add(arith::mul(vk, vk), sk1);

        if vtv < arith::mul(COLLINEAR_EPS, orig[pj]) {
            cols[pj] = piv;
            break;
        }
        if norm == 0.0 {
            rdiag.push(0.0);
        } else {
            rdiag.push(if a > 0.0 { -norm } else { norm });

            let tail = &piv[kk + 1..];
            let reflect = |c: &mut [f64]| {
                let (head, rest) = c[kk..].split_first_mut().expect("kk < n");
                let mut s = arith::add(0.0, arith::mul(vk, *head));
                if ones {
                    for &t in rest.iter() {
                        s = arith::add(s, mul1(t));
                    }
                } else {
                    for (&vi, &t) in tail.iter().zip(rest.iter()) {
                        s = arith::add(s, arith::mul(vi, t));
                    }
                }
                let f = arith::div(arith::mul(2.0, s), vtv);
                *head = arith::sub(*head, arith::mul(f, vk));
                if ones {
                    let f1 = arith::mul(f, 1.0);
                    for t in rest.iter_mut() {
                        *t = arith::sub(*t, f1);
                    }
                } else {
                    for (t, &vi) in rest.iter_mut().zip(tail) {
                        *t = arith::sub(*t, arith::mul(f, vi));
                    }
                }
            };
            for &j in &rest {
                reflect(&mut cols[j][..]);
            }
            reflect(&mut qty[..]);
        }
        cols[pj] = piv;
        for &j in &rest {
            let r = cols[j][kk];
            down[j] = arith::sub(down[j], arith::mul(r, r));
        }
        steps += 1;
    }
    let r = steps;

    let rr = |i: usize, jj: usize| {
        if i == jj {
            rdiag[i]
        } else {
            cols[perm[jj]][i]
        }
    };

    let mut beta = vec![0.0; r];
    for i in (0..r).rev() {
        let mut s = 0.0;
        for jj in (i + 1..r).rev() {
            s = arith::add(s, arith::mul(rr(i, jj), beta[jj]));
        }
        let t = arith::sub(qty[i], s);
        beta[i] = if rdiag[i] == 0.0 {
            0.0
        } else {
            arith::div(t, rdiag[i])
        };
    }

    let mut coef = vec![0.0; ncols];
    let mut at: Vec<Option<usize>> = vec![None; ncols];
    for i in 0..r {
        coef[perm[i]] = beta[i];
        at[perm[i]] = Some(i);
    }
    let mut ss_resid = 0.0;
    for &t in &qty[r.min(n)..] {
        ss_resid = arith::add(ss_resid, arith::mul(t, t));
    }
    let ss_reg = arith::sub(ss_total, ss_resid);
    let p = r;
    let off = usize::from(constant);
    let df = nf - p as f64;
    let df_reg = (p - off.min(p)) as f64;
    let ms_resid = if df > 0.0 {
        arith::div(ss_resid, df)
    } else {
        0.0
    };

    let mut rinv = vec![vec![0.0; r]; r];
    for i in (0..r).rev() {
        let (head, below) = rinv.split_at_mut(i + 1);
        for (c, cell) in head[i].iter_mut().enumerate() {
            let mut s = if i == c { 1.0 } else { 0.0 };
            for (off, row) in below.iter().enumerate() {
                s = arith::sub(s, arith::mul(rr(i, i + 1 + off), row[c]));
            }
            *cell = if rdiag[i] == 0.0 {
                0.0
            } else {
                arith::div(s, rdiag[i])
            };
        }
    }
    let cov = |a: usize, b: usize| {
        if df <= 0.0 {
            return 0.0;
        }
        let mut s = 0.0;
        for (&p, &q) in rinv[a].iter().zip(&rinv[b]) {
            s = arith::add(s, arith::mul(p, q));
        }
        arith::div(arith::mul(s, ss_resid), df)
    };
    let cov_cols = |a: usize, b: usize| match (at[a], at[b]) {
        (Some(i), Some(j)) => cov(i, j),
        _ => 0.0,
    };
    let se_m: Vec<f64> = (0..k).map(|j| x87::sqrt(cov_cols(j, j))).collect();
    let (b, se_b) = if constant {
        let mut b = ybar;
        for j in 0..k {
            b = arith::sub(b, arith::mul(xbar[j], coef[j]));
        }
        let o = k;
        let mut v = cov_cols(o, o);
        for (j, &xj) in xbar.iter().enumerate().take(k) {
            v = arith::add(v, arith::mul(arith::mul(xj, xj), cov_cols(j, j)));
        }
        for j in 0..k {
            for l in j + 1..k {
                let t = arith::mul(arith::mul(2.0 * xbar[j], xbar[l]), cov_cols(j, l));
                v = arith::add(v, t);
            }
        }
        for (j, &xj) in xbar.iter().enumerate().take(k) {
            v = arith::add(v, arith::mul(-2.0 * xj, cov_cols(o, j)));
        }
        (b, Some(x87::sqrt(v)))
    } else {
        (0.0, None)
    };
    let r2 = if ss_total == 0.0 {
        1.0
    } else {
        arith::div(ss_reg, ss_total)
    };
    let f = if df > 0.0 && ss_resid > 0.0 {
        arith::div(arith::div(ss_reg, df_reg), ms_resid)
    } else {
        f64::NAN
    };
    Ok(Fit {
        m: coef[..k].to_vec(),
        b,
        se_m,
        se_b,
        r2,
        se_y: x87::sqrt(ms_resid),
        f,
        df,
        ss_reg,
        ss_resid,
    })
}

#[inline]
fn mul1(x: f64) -> f64 {
    const LO: f64 = 4.909093465297727e-91;
    const HI: f64 = 2.037035976334486e90;
    if (LO..=HI).contains(&x.abs()) {
        x
    } else {
        arith::mul(1.0, x)
    }
}

pub fn fit_line(xs: &[f64], ys: &[f64], log: bool) -> Option<(f64, f64)> {
    let mut y = ys.to_vec();
    if log {
        for v in y.iter_mut() {
            if *v <= 0.0 {
                return None;
            }
            *v = x87::ln(*v);
        }
    }
    let d = Design {
        row: false,
        dims: (y.len(), 1),
        y,
        x: vec![xs.to_vec()],
    };
    let f = fit(&d, true).ok()?;
    Some((f.m[0], f.b))
}

fn opt_flag(o: Option<&Operand>, default: bool) -> R<bool> {
    match o {
        None | Some(Operand::Missing) => Ok(default),
        Some(Operand::Val(v)) => boolean(v),
        Some(Operand::Ref(_)) => Err(XlError::VALUE),
    }
}

fn log_y(d: &mut Design) {
    for v in d.y.iter_mut() {
        *v = x87::ln(*v);
    }
}

pub fn linest(ctx: &mut dyn Host, o: &[Operand], log: bool) -> Operand {
    let r = (|| {
        let (constant, stats) = (opt_flag(o.get(2), true), opt_flag(o.get(3), false));

        let fe = constant.as_ref().err().or(stats.as_ref().err()).copied();
        let mut d = design(ctx, &o[0], present(o.get(1)), fe, log)?;
        let (constant, stats) = (constant?, stats?);
        if log {
            log_y(&mut d);
        }
        let f = fit(&d, constant)?;
        let k = f.m.len();
        let cols = k + 1;
        let tr = |x: f64| if log { x87::exp(x) } else { x };
        let mut first: Vec<Value> = f.m.iter().rev().map(|&m| Value::num(tr(m))).collect();
        first.push(Value::num(if constant {
            tr(f.b)
        } else if log {
            1.0
        } else {
            0.0
        }));
        if !stats {
            return Ok(Array::new(1, cols as u32, first).into_value());
        }
        let na = || Value::Error(XlError::NA);
        let mut data = first;
        data.extend(f.se_m.iter().rev().map(|&s| Value::num(s)));
        data.push(match f.se_b {
            Some(s) => Value::num(s),
            None => na(),
        });
        let mut row3 = vec![Value::num(f.r2), Value::num(f.se_y)];
        let mut row4 = vec![Value::num(f.f), Value::num(f.df)];
        let mut row5 = vec![Value::num(f.ss_reg), Value::num(f.ss_resid)];
        for row in [&mut row3, &mut row4, &mut row5] {
            row.truncate(cols);
            while row.len() < cols {
                row.push(na());
            }
        }
        data.extend(row3);
        data.extend(row4);
        data.extend(row5);
        Ok(Array::new(5, cols as u32, data).into_value())
    })();
    Operand::Val(val(r))
}

pub fn trend(ctx: &mut dyn Host, o: &[Operand], log: bool) -> Operand {
    let r = (|| {
        let constant = opt_flag(o.get(3), true);
        let xo = present(o.get(1));

        let new_x_err = match o.get(2) {
            Some(Operand::Val(Value::Error(e))) => Some(*e),
            _ => None,
        };
        let flag_err = new_x_err.or(constant.as_ref().err().copied());
        let mut d = design(ctx, &o[0], xo, flag_err, log)?;
        let constant = constant?;
        if log {
            log_y(&mut d);
        }
        let f = fit(&d, constant)?;
        let k = f.m.len();

        let (rows, cols, nx) = match present(o.get(2)) {
            Some(op) => {
                let (r, c, vals) = grid_values(ctx, op)?;
                let (r, c) = (r as usize, c as usize);
                if k > 1 && (if d.row { r != k } else { c != k }) {
                    return Err(XlError::REF);
                }
                (r, c, to_numbers(vals)?)
            }
            None => match xo {
                Some(op) => numeric_grid(ctx, op)?,
                None => {
                    let n = d.y.len();
                    let v: Vec<f64> = (1..=n).map(|i| i as f64).collect();
                    (d.dims.0, d.dims.1, v)
                }
            },
        };

        let predict = |xs: &[f64]| -> Value {
            if log {
                let mut p = 1.0;
                for (j, &x) in xs.iter().enumerate() {
                    p = x87::mul(p, x87::exp(x87::mul(f.m[j], x)));
                }
                return Value::num(x87::mul(p, x87::exp(f.b)));
            }
            let mut s = 0.0;
            for (j, &x) in xs.iter().enumerate() {
                s = x87::add(s, x87::mul(f.m[j], x));
            }
            Value::num(x87::add(f.b, s))
        };
        if k == 1 {
            let out: Vec<Value> = nx.iter().map(|&x| predict(&[x])).collect();
            return Ok(array_or_scalar(rows as u32, cols as u32, |r, c| {
                out[r as usize * cols + c as usize].clone()
            }));
        }

        if d.row {
            if rows != k {
                return Err(XlError::REF);
            }
            let out: Vec<Value> = (0..cols)
                .map(|i| predict(&(0..k).map(|j| nx[j * cols + i]).collect::<Vec<_>>()))
                .collect();
            Ok(array_or_scalar(1, cols as u32, |_, c| {
                out[c as usize].clone()
            }))
        } else {
            if cols != k {
                return Err(XlError::REF);
            }
            let out: Vec<Value> = (0..rows)
                .map(|i| predict(&nx[i * cols..(i + 1) * cols]))
                .collect();
            Ok(array_or_scalar(rows as u32, 1, |r, _| {
                out[r as usize].clone()
            }))
        }
    })();
    Operand::Val(val(r))
}

#[cfg(test)]
mod fit_tests {
    use super::*;

    fn dot87(a: &[f64], b: &[f64]) -> f64 {
        let mut s = 0.0;
        for (&x, &y) in a.iter().zip(b) {
            s = arith::add(s, arith::mul(x, y));
        }
        s
    }

    fn fit_reference(d: &Design, constant: bool) -> R<Fit> {
        let n = d.y.len();
        let k = d.x.len();
        let nf = n as f64;
        let mean = |v: &[f64]| {
            let mut s = 0.0;
            for &t in v {
                s = arith::add(s, t);
            }
            arith::div(s, nf)
        };
        let xbar: Vec<f64> = d.x.iter().map(|c| mean(c)).collect();
        let ybar = mean(&d.y);

        let mut cols: Vec<Vec<f64>> =
            d.x.iter()
                .zip(&xbar)
                .map(|(c, &m)| {
                    let m = if constant { m } else { 0.0 };
                    c.iter().map(|&t| arith::sub(t, m)).collect()
                })
                .collect();
        let mut orig: Vec<f64> = cols.iter().map(|c| dot87(c, c)).collect();
        if constant {
            cols.push(vec![1.0; n]);
            orig.push(nf);
        }
        let yc = if constant { ybar } else { 0.0 };
        let mut qty: Vec<f64> = d.y.iter().map(|&t| arith::sub(t, yc)).collect();
        let ss_total = dot87(&qty, &qty);
        let mut down = orig.clone();

        let ncols = cols.len();
        let mut perm: Vec<usize> = (0..ncols).collect();
        let mut rdiag: Vec<f64> = Vec::new();
        let mut steps = 0usize;
        while steps < ncols && steps < n {
            let kk = steps;
            let pos = if constant && kk == 0 {
                ncols - 1
            } else {
                let mut best = kk;
                for p in kk + 1..ncols {
                    if arith::sub(down[perm[p]], down[perm[best]]) > 0.0 {
                        best = p;
                    }
                }
                let j = perm[best];
                if down[j] < arith::mul(orig[j], COLLINEAR_EPS) {
                    break;
                }
                best
            };
            perm.swap(kk, pos);
            let pj = perm[kk];
            let piv = &cols[pj];
            let sk = dot87(&piv[kk..], &piv[kk..]);
            let sk1 = dot87(&piv[kk + 1..], &piv[kk + 1..]);
            let norm = x87::sqrt(sk);
            let a = piv[kk];
            let rest: Vec<usize> = perm[kk + 1..].to_vec();
            let vk = if a > 0.0 {
                arith::add(a, norm)
            } else {
                arith::sub(a, norm)
            };
            let vtv = arith::add(arith::mul(vk, vk), sk1);

            if vtv < arith::mul(COLLINEAR_EPS, orig[pj]) {
                break;
            }
            if norm == 0.0 {
                rdiag.push(0.0);
            } else {
                rdiag.push(if a > 0.0 { -norm } else { norm });
                let v: Vec<f64> = std::iter::once(vk)
                    .chain(piv[kk + 1..].iter().copied())
                    .collect();
                let reflect = |c: &mut [f64]| {
                    let s = dot87(&v, &c[kk..]);
                    let f = arith::div(arith::mul(2.0, s), vtv);
                    for (t, &vi) in c[kk..].iter_mut().zip(&v) {
                        *t = arith::sub(*t, arith::mul(f, vi));
                    }
                };
                for &j in &rest {
                    reflect(&mut cols[j][..]);
                }
                reflect(&mut qty[..]);
            }
            for &j in &rest {
                let r = cols[j][kk];
                down[j] = arith::sub(down[j], arith::mul(r, r));
            }
            steps += 1;
        }
        let r = steps;

        let rr = |i: usize, jj: usize| {
            if i == jj {
                rdiag[i]
            } else {
                cols[perm[jj]][i]
            }
        };

        let mut beta = vec![0.0; r];
        for i in (0..r).rev() {
            let mut s = 0.0;
            for jj in (i + 1..r).rev() {
                s = arith::add(s, arith::mul(rr(i, jj), beta[jj]));
            }
            let t = arith::sub(qty[i], s);
            beta[i] = if rdiag[i] == 0.0 {
                0.0
            } else {
                arith::div(t, rdiag[i])
            };
        }

        let mut coef = vec![0.0; ncols];
        let mut at: Vec<Option<usize>> = vec![None; ncols];
        for i in 0..r {
            coef[perm[i]] = beta[i];
            at[perm[i]] = Some(i);
        }
        let mut ss_resid = 0.0;
        for &t in &qty[r.min(n)..] {
            ss_resid = arith::add(ss_resid, arith::mul(t, t));
        }
        let ss_reg = arith::sub(ss_total, ss_resid);
        let p = r;
        let off = usize::from(constant);
        let df = nf - p as f64;
        let df_reg = (p - off.min(p)) as f64;
        let ms_resid = if df > 0.0 {
            arith::div(ss_resid, df)
        } else {
            0.0
        };

        let mut rinv = vec![vec![0.0; r]; r];
        for i in (0..r).rev() {
            let (head, below) = rinv.split_at_mut(i + 1);
            for (c, cell) in head[i].iter_mut().enumerate() {
                let mut s = if i == c { 1.0 } else { 0.0 };
                for (off, row) in below.iter().enumerate() {
                    s = arith::sub(s, arith::mul(rr(i, i + 1 + off), row[c]));
                }
                *cell = if rdiag[i] == 0.0 {
                    0.0
                } else {
                    arith::div(s, rdiag[i])
                };
            }
        }
        let cov = |a: usize, b: usize| {
            if df <= 0.0 {
                return 0.0;
            }
            let mut s = 0.0;
            for (&p, &q) in rinv[a].iter().zip(&rinv[b]) {
                s = arith::add(s, arith::mul(p, q));
            }
            arith::div(arith::mul(s, ss_resid), df)
        };
        let cov_cols = |a: usize, b: usize| match (at[a], at[b]) {
            (Some(i), Some(j)) => cov(i, j),
            _ => 0.0,
        };
        let se_m: Vec<f64> = (0..k).map(|j| x87::sqrt(cov_cols(j, j))).collect();
        let (b, se_b) = if constant {
            let mut b = ybar;
            for j in 0..k {
                b = arith::sub(b, arith::mul(xbar[j], coef[j]));
            }
            let o = k;
            let mut v = cov_cols(o, o);
            for (j, &xj) in xbar.iter().enumerate().take(k) {
                v = arith::add(v, arith::mul(arith::mul(xj, xj), cov_cols(j, j)));
            }
            for j in 0..k {
                for l in j + 1..k {
                    let t = arith::mul(arith::mul(2.0 * xbar[j], xbar[l]), cov_cols(j, l));
                    v = arith::add(v, t);
                }
            }
            for (j, &xj) in xbar.iter().enumerate().take(k) {
                v = arith::add(v, arith::mul(-2.0 * xj, cov_cols(o, j)));
            }
            (b, Some(x87::sqrt(v)))
        } else {
            (0.0, None)
        };
        let r2 = if ss_total == 0.0 {
            1.0
        } else {
            arith::div(ss_reg, ss_total)
        };
        let f = if df > 0.0 && ss_resid > 0.0 {
            arith::div(arith::div(ss_reg, df_reg), ms_resid)
        } else {
            f64::NAN
        };
        Ok(Fit {
            m: coef[..k].to_vec(),
            b,
            se_m,
            se_b,
            r2,
            se_y: x87::sqrt(ms_resid),
            f,
            df,
            ss_reg,
            ss_resid,
        })
    }

    fn bits(f: &Fit) -> Vec<u64> {
        let mut v: Vec<u64> = f.m.iter().chain(&f.se_m).map(|x| x.to_bits()).collect();
        v.extend([f.b, f.r2, f.se_y, f.f, f.df, f.ss_reg, f.ss_resid].map(f64::to_bits));
        v.push(f.se_b.map_or(u64::MAX, f64::to_bits));
        v
    }

    #[test]
    fn mul1_is_the_product_by_one() {
        let mut xs = vec![
            0.0,
            -0.0,
            1.0,
            -1.0,
            f64::MIN_POSITIVE,
            5e-324,
            f64::MAX,
            1e300,
            1e-300,
        ];
        for e in -1100..1030 {
            let x = 2f64.powi(e);
            xs.extend([x, -x, x * 1.5, x * (1.0 - f64::EPSILON)]);
        }
        for x in xs {
            assert_eq!(mul1(x).to_bits(), arith::mul(1.0, x).to_bits(), "{x:e}");
        }
    }

    #[test]
    fn fit_matches_the_reference() {
        let mut seed = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = move || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            seed
        };
        let mut cases = 0;
        for round in 0..3000 {
            let n = match round % 5 {
                0 => 1 + (next() % 4) as usize,
                1 => 300 + (next() % 700) as usize,
                _ => 2 + (next() % 40) as usize,
            };
            let k = 1 + (next() % 4) as usize;
            let kind = next() % 8;
            let mut val = |i: usize| -> f64 {
                let r = next();
                match (kind, r % 23) {
                    (0, _) => (r % 1000) as f64,
                    (_, 0) => 1e300 * ((r >> 8) % 7) as f64,
                    (_, 1) => 1e-310 * ((r >> 8) % 7) as f64,
                    (_, 2) => 0.0,
                    (_, 3) => 1e154,
                    (_, 4) => i as f64,
                    _ => {
                        ((r >> 11) as f64 / (1u64 << 53) as f64 - 0.5)
                            * 10f64.powi((r % 9) as i32 - 3)
                    }
                }
            };
            let y: Vec<f64> = (0..n).map(&mut val).collect();
            let mut x: Vec<Vec<f64>> = (0..k).map(|_| (0..n).map(&mut val).collect()).collect();
            match next() % 6 {
                0 if k > 1 => x[1] = x[0].iter().map(|t| t * 2.0).collect(),
                1 => x[0] = vec![3.0; n],
                _ => {}
            }
            let d = Design {
                row: false,
                dims: (n, 1),
                y,
                x,
            };
            for constant in [true, false] {
                let (a, b) = (fit(&d, constant), fit_reference(&d, constant));
                match (a, b) {
                    (Ok(a), Ok(b)) => {
                        assert_eq!(bits(&a), bits(&b), "round {round} constant {constant}")
                    }
                    (a, b) => assert_eq!(a.err(), b.err(), "round {round}"),
                }
                cases += 1;
            }
        }
        assert_eq!(cases, 6000);
    }
}
