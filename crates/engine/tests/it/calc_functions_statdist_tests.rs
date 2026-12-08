use xlcalc::Workbook;
use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
use xlcalc_fnlib::statdist::ibeta;

fn eval(formula: &str) -> Value {
    let mut wb = Workbook::new();
    let s = wb.book().model.sheet_at(0).id;
    let a = CellAddr::new(s, 0, 0);
    wb.set_input(a, formula).unwrap();
    wb.book().value(a)
}

fn num(formula: &str) -> f64 {
    match eval(formula) {
        Value::Number(n) => n,
        other => panic!("{formula}: expected a number, got {other:?}"),
    }
}

#[test]
fn incomplete_gamma_and_beta() {
    assert!((num("=GAMMA.DIST(2,1,1,TRUE)") - (1.0 - (-2.0f64).exp())).abs() < 1e-16);
    assert!((num("=CHISQ.DIST.RT(4,2)") - (-2.0f64).exp()).abs() < 1e-17);
    assert_eq!(ibeta::ibeta(2.0, 3.0, 0.5), 0.6875);
    assert_eq!(ibeta::ibeta(1.0, 1.0, 0.25), 0.25);
}

#[test]
fn worksheet_values() {
    assert_eq!(num("=NORM.S.DIST(0,TRUE)"), 0.5);
    assert_eq!(num("=ERF(0)"), 0.0);
    assert_eq!(num("=T.DIST(0,5,TRUE)"), 0.5);
    assert_eq!(num("=CORREL({1,2,3},{1,2,3})"), 1.0);
    assert_eq!(num("=PERCENTILE({1,2,3,4},0.5)"), 2.5);
    assert!((num("=CHISQ.INV(0.5,2)") - 2.0 * std::f64::consts::LN_2).abs() < 1e-15);
    assert!(matches!(eval("=NORM.S.INV(0)"), Value::Error(_)));
}

#[test]
fn extreme_arguments_terminate() {
    for f in [
        "=CHISQ.DIST(5E+9,1E+10,TRUE)",
        "=GAMMA.DIST(1E+6,1E+6,1,TRUE)",
        "=BETA.DIST(0.5,1E+6,1E+6,TRUE)",
        "=T.DIST(1,1E+10,TRUE)",
        "=F.DIST(1,1E+10,1E+10,TRUE)",
        "=BINOM.DIST(500000,1000000,0.5,TRUE)",
        "=BINOM.INV(1000000,0.5,0.5)",
        "=POISSON.DIST(1E+6,1E+6,TRUE)",
        "=T.INV(1E-300,1)",
        "=CHISQ.INV.RT(1E-300,3)",
        "=GAMMA.INV(0.999999999,1E+6,1)",
        "=BETA.INV(1E-300,0.01,100)",
    ] {
        let _ = eval(f);
    }
}

#[test]
fn mode_scalar_error_against_union() {
    use xlcalc_core::XlError;
    for f in ["MODE", "MODE.SNGL", "MODE.MULT"] {
        assert!(matches!(
            eval(&format!("={f}(#N/A,(B1:B2,D1:D2))")),
            Value::Error(XlError::NA)
        ));
        assert!(matches!(
            eval(&format!("={f}(#DIV/0!,#N/A,(B1:B2,D1:D2))")),
            Value::Error(XlError::DIV0)
        ));
        assert!(matches!(
            eval(&format!("={f}((B1:B2,D1:D2),#N/A)")),
            Value::Error(XlError::VALUE)
        ));
    }
}

#[test]
fn corpus_branch_edges() {
    use xlcalc_core::XlError;

    assert_eq!(
        xlcalc_fnlib::statdist::special::gamma_xl(f64::EPSILON),
        4503599627370495.5
    );

    let y = std::f64::consts::FRAC_1_SQRT_2;
    assert!(y * y > 0.5);
    assert!(xlcalc_fnlib::statdist::invnorm::inverse_erf(y).is_finite());

    assert!(matches!(
        eval("=HYPGEOM.DIST(-0.5,5,4,10,FALSE)"),
        Value::Error(XlError::NUM)
    ));
    assert!(matches!(
        eval("=HYPGEOMDIST(1,5,-0.5,10)"),
        Value::Error(XlError::NUM)
    ));
}

#[test]
fn raw_sign_and_rank_edges() {
    use xlcalc_core::XlError;
    for f in [
        "=POISSON.DIST(-0.5,2,TRUE)",
        "=NEGBINOM.DIST(-0.5,3,0.5,FALSE)",
        "=NEGBINOMDIST(-0.5,3,0.5)",
        "=BINOM.DIST.RANGE(-0.5,0.5,0)",
        "=CRITBINOM(-0.5,0.5,0.5)",
    ] {
        assert!(matches!(eval(f), Value::Error(XlError::NUM)), "{f}");
    }

    assert!((num("=NEGBINOM.DIST(0,3,0.5,TRUE)") - 0.125).abs() < 1e-15);
    assert!((num("=PERCENTRANK.INC({1,2,3,4},2.5)") - 0.5).abs() < 1e-15);
    assert!((num("=PERCENTRANK.EXC({1,2,3,4},2.5)") - 0.5).abs() < 1e-15);
    assert!(matches!(
        eval("=PERCENTRANK.INC({1,2,3,4},5)"),
        Value::Error(XlError::NA)
    ));
}

#[test]
fn percentrank_counting_equals_sorting() {
    use xlcalc_fnlib::statdist::desc::{percentrank_value, rank_stats, rank_stats_sorted};
    let mut g = 0x2545_f491_4f6c_dd1du64;
    let mut next = |m: u64| {
        g ^= g << 13;
        g ^= g >> 7;
        g ^= g << 17;
        g % m
    };
    let mut checked = 0;
    for _ in 0..4000 {
        let n = 1 + next(40) as usize;
        let span = [3, 10, 1000, 1_000_000][next(4) as usize];
        let frac = next(3);
        let v: Vec<f64> = (0..n)
            .map(|_| {
                let k = next(span) as f64 - (span / 2) as f64;
                match (frac, next(12)) {
                    (_, 0) => {
                        if next(2) == 0 {
                            0.0
                        } else {
                            -0.0
                        }
                    }
                    (0, _) => k,
                    (1, _) => k / 8.0,
                    _ => k / 3.0 + 0.1,
                }
            })
            .collect();
        for _ in 0..8 {
            let x = match next(4) {
                0 => v[next(n as u64) as usize],
                1 => v[next(n as u64) as usize] + 0.5,
                2 => next(span) as f64 - (span / 2) as f64,
                _ => (next(2 * span) as f64 - span as f64) / 7.0,
            };
            let (a, b) = (rank_stats(&v, x), rank_stats_sorted(&v, x));
            assert_eq!((a.n, a.less, a.found), (b.n, b.less, b.found), "{v:?} {x}");
            if !a.found && a.less > 0 && a.less < a.n {
                assert!(a.lo == b.lo && a.hi == b.hi, "{v:?} {x}: {a:?} {b:?}");
            }
            for sig in [1.0, 3.0, 6.0] {
                for exclusive in [false, true] {
                    let (p, q) = (
                        percentrank_value(&a, x, sig, exclusive),
                        percentrank_value(&b, x, sig, exclusive),
                    );
                    let same = match (p, q) {
                        (Ok(p), Ok(q)) => p.to_bits() == q.to_bits(),
                        (Err(p), Err(q)) => p == q,
                        _ => false,
                    };
                    assert!(same, "{v:?} {x} {sig} {exclusive}: {p:?} {q:?}");
                    checked += 1;
                }
            }
        }
    }
    assert!(checked > 100_000);
}
