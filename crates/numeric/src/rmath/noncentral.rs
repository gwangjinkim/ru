// SPDX-License-Identifier: GPL-2.0-or-later
//
// Modified translations into Rust of GNU R's C sources, which keep their copyright notices:
//
// GNU R: src/nmath/pnchisq.c
//     Algorithm AS 275 Appl.Statist. (1992), vol.41, no.2
//     original  (C) 1992	     Royal Statistical Society
//     parameter ncp.  pnchisq_raw is based on
//     Algorithm AS275: Computing the non-central chi-squared
//     Copyright (C) 2000-2025  The R Core Team
//     Copyright (C) 2003-2015  The R Foundation
// GNU R: src/nmath/qnchisq.c
//     Copyright (C) 2000--2020  The R Core Team
//     Copyright (C) 2004	      The R Foundation
//     Copyright (C) 1995, 1996  Robert Gentleman and Ross Ihaka
// GNU R: src/nmath/dnchisq.c
//     Copyright (C) 1998 Ross Ihaka
//     Copyright (C) 2000-15 The R Core Team
//     Copyright (C) 2004-15 The R Foundation
// GNU R: src/nmath/pnbeta.c
//     Copyright (C) 2000-2015 The R Core Team
//     Algorithm AS 226 Appl. Statist. (1987) Vol. 36, No. 2
//     original (C) Royal Statistical Society 1987, 1990, 1995
// GNU R: src/nmath/qnbeta.c
//     Copyright (C) 2006 The R Core Team
// GNU R: src/nmath/dnbeta.c
//     Copyright (C) 2000-2021 The R Core Team
//     Copyright (C) 1998 Ross Ihaka
// GNU R: src/nmath/pnt.c
//     Copyright (C) 1998-2015 The R Core Team
//     based on AS243 (C) 1989 Royal Statistical Society
//     /*  Algorithm AS 243  Lenth,R.V. (1989). Appl. Statist., Vol.38, 185-189.

//! The noncentral chi-squared, beta and t distributions as GNU R's nmath computes them.
//!
//! These follow nmath's algorithms, stopping rules and `long double` accumulators operation by
//! operation (`pnchisq.c`, `qnchisq.c`, `dnchisq.c`, `pnbeta.c`, `qnbeta.c`, `dnbeta.c` and
//! `pnt.c`). Where nmath stops at an absolute error of 1e-9 or cancels, so do these: a more
//! accurate answer would differ from the one an R program prints.

use super::*;

fn ld(value: f64) -> LongDouble {
    LongDouble::from(value)
}

/// `M_LN2 * DBL_MIN_EXP`: the smallest logarithm whose exponential is a normal double.
const SMALLEST_LOG: f64 = M_LN2 * DBL_MIN_EXP as f64;

#[contraction::contract]
pub fn dnchisq(x: f64, df: f64, ncp: f64, log: bool) -> f64 {
    const EPS: f64 = 5e-15;
    if x.is_nan() || df.is_nan() || ncp.is_nan() {
        return x + df + ncp;
    }
    if !finite(df) || !finite(ncp) || ncp < 0.0 || df < 0.0 {
        return f64::NAN;
    }
    if x < 0.0 {
        return d0(log);
    }
    if x == 0.0 && df < 2.0 {
        return f64::INFINITY;
    }
    if ncp == 0.0 {
        return if df > 0.0 {
            dchisq(x, df, log)
        } else {
            d0(log)
        };
    }
    if x == f64::INFINITY {
        return d0(log);
    }
    let half = 0.5 * ncp;
    let mut peak = ((-(2.0 + df) + ((2.0 - df) * (2.0 - df) + 4.0 * ncp * x).sqrt()) / 4.0).ceil();
    if peak < 0.0 {
        peak = 0.0;
    }
    let mut peak_df = 0.0;
    let mut middle = 0.0;
    if finite(peak) {
        peak_df = df + 2.0 * peak;
        middle = dpois_raw(peak, half, false) * dchisq(x, peak_df, false);
    }
    if middle == 0.0 {
        if log || ncp > 1000.0 {
            let mean = df + ncp;
            let ratio = mean / (mean + ncp);
            return dchisq(x * ratio, mean * ratio, log);
        }
        return d0(log);
    }
    let mut sum = ld(middle);
    let mut term = ld(middle);
    let (mut degrees, mut index) = (peak_df, peak);
    let product = x * half;
    loop {
        index += 1.0;
        let q = product / index / degrees;
        degrees += 2.0;
        term = term * ld(q);
        sum = sum + term;
        if !(q >= 1.0 || term * ld(q) > ld((1.0 - q) * EPS) || term > ld(1e-10) * sum) {
            break;
        }
    }
    (term, degrees, index) = (ld(middle), peak_df, peak);
    while index != 0.0 {
        degrees -= 2.0;
        let q = index * degrees / product;
        index -= 1.0;
        term = term * ld(q);
        sum = sum + term;
        if q < 1.0 && term * ld(q) <= ld((1.0 - q) * EPS) {
            break;
        }
    }
    d_val(sum.to_f64(), log)
}

#[contraction::contract]
pub fn pnchisq(x: f64, df: f64, ncp: f64, lower: bool, log: bool) -> f64 {
    if x.is_nan() || df.is_nan() || ncp.is_nan() {
        return x + df + ncp;
    }
    if !finite(df) || !finite(ncp) || df < 0.0 || ncp < 0.0 {
        return f64::NAN;
    }
    let accuracy = (1e-12, 8.0 * DBL_EPSILON, 1_000_000);
    let mut answer = pnchisq_raw(x, df, ncp, accuracy, lower, log);
    if x <= 0.0 || x == f64::INFINITY {
        return answer;
    }
    if ncp >= 80.0 {
        if lower {
            answer = fmin2(answer, d1(log));
        } else {
            if answer
                < (if log {
                    -10.0 * std::f64::consts::LN_10
                } else {
                    1e-10
                })
            {
                precision_warning("pnchisq");
            }
            if !log && answer < 0.0 {
                answer = 0.0;
            }
        }
    }
    if !log || answer < -1e-8 {
        return answer;
    }
    // The probability is near one, where the other tail keeps more digits.
    (-pnchisq_raw(x, df, ncp, accuracy, !lower, false)).ln_1p()
}

/// nmath's `pnchisq_raw`, with `(errmax, reltol, itrmax)` as `accuracy`.
#[contraction::contract]
fn pnchisq_raw(
    x: f64,
    f: f64,
    theta: f64,
    (errmax, reltol, itrmax): (f64, f64, i32),
    lower: bool,
    log: bool,
) -> f64 {
    if x <= 0.0 {
        if x == 0.0 && f == 0.0 {
            let atom = -0.5 * theta;
            return match (lower, log) {
                (true, _) => d_exp(atom, log),
                (false, true) => log1_exp(atom),
                (false, false) => -atom.exp_m1(),
            };
        }
        return dt0(lower, log);
    }
    if !finite(x) {
        return dt1(lower, log);
    }
    if theta < 80.0 {
        if lower && f > 0.0 && x.ln() < M_LN2 + 2.0 / f * (lgammafn(f / 2.0 + 1.0) + SMALLEST_LOG) {
            // Every component would underflow, so the sum runs on the log scale.
            let lambda = 0.5 * theta;
            let log_lambda = lambda.ln();
            let mut pr = -lambda;
            let (mut sum, mut sum2) = (f64::NEG_INFINITY, f64::NEG_INFINITY);
            let mut i = 0;
            while i < 110 {
                sum2 = logspace_add(sum2, pr);
                sum = logspace_add(sum, pr + pchisq(x, f + f64::from(2 * i), lower, true));
                if sum2 >= -1e-15 {
                    break;
                }
                i += 1;
                pr += log_lambda - f64::from(i).ln();
            }
            let answer = sum - sum2;
            return if log {
                answer
            } else {
                ld(answer).exp().to_f64()
            };
        }
        let lambda = ld(0.5 * theta);
        let mut pr = ld(-0.5 * theta).exp();
        let (mut sum, mut sum2) = (LongDouble::ZERO, LongDouble::ZERO);
        let mut i = 0;
        while i < 110 {
            sum2 = sum2 + pr;
            sum = sum + pr * ld(pchisq(x, f + f64::from(2 * i), lower, false));
            if sum2 >= ld(1.0 - 1e-15) {
                break;
            }
            i += 1;
            pr = pr * (lambda / ld(f64::from(i)));
        }
        let answer = sum / sum2;
        return if log {
            answer.ln().to_f64()
        } else {
            answer.to_f64()
        };
    }

    let lambda = 0.5 * theta;
    let mut weight_underflows = -lambda < SMALLEST_LOG;
    let mut log_weight = ld(-1.0);
    let mut log_lambda = -1.0;
    let mut u = if weight_underflows {
        log_weight = ld(-lambda);
        log_lambda = lambda.ln();
        LongDouble::ZERO
    } else {
        ld((-lambda).exp())
    };
    let mut v = u;
    let x2 = 0.5 * x;
    let f2 = 0.5 * f;
    let mut f_x_2n = f - x;
    let near = x2 - f2;
    let mut lt = if f2 * DBL_EPSILON > 0.125 && near.abs() < DBL_EPSILON.sqrt() * f2 {
        let t = ld(near);
        (ld(1.0) - t) * (ld(2.0) - t / ld(f2 + 1.0)) - ld(M_LN_SQRT_2PI) - ld(0.5 * (f2 + 1.0).ln())
    } else {
        ld(f2 * x2.ln() - x2 - lgammafn(f2 + 1.0))
    };
    let mut step_underflows = lt < ld(SMALLEST_LOG);
    let mut log_x = -1.0;
    let mut t;
    let mut term;
    if step_underflows {
        if x > f + theta + 5.0 * (2.0 * (f + 2.0 * theta)).sqrt() {
            return dt1(lower, log);
        }
        log_x = x.ln();
        term = 0.0;
        t = LongDouble::ZERO;
    } else {
        t = lt.exp();
        term = (v * t).to_f64();
    }
    let mut answer = ld(term);
    let mut f_2n = f + 2.0;
    f_x_2n += 2.0;
    let mut n = 1;
    while n <= itrmax {
        if f_x_2n > 0.0 {
            let bound = (t * ld(x) / ld(f_x_2n)).to_f64();
            if bound <= errmax && ld(term) <= ld(reltol) * answer {
                break;
            }
        }
        if weight_underflows {
            log_weight = log_weight + ld(log_lambda - f64::from(n).ln());
            if log_weight >= ld(SMALLEST_LOG) {
                u = log_weight.exp();
                v = u;
                weight_underflows = false;
            }
        } else {
            u = u * ld(lambda / f64::from(n));
            v = v + u;
        }
        if step_underflows {
            lt = lt + ld(log_x - f_2n.ln());
            if lt >= ld(SMALLEST_LOG) {
                t = lt.exp();
                step_underflows = false;
            }
        } else {
            t = t * ld(x / f_2n);
        }
        if !weight_underflows && !step_underflows {
            term = (v * t).to_f64();
            answer = answer + ld(term);
        }
        n += 1;
        f_2n += 2.0;
        f_x_2n += 2.0;
    }
    if n > itrmax {
        warning(format!(
            "pnchisq(x={}, f={}, theta={}, ..): not converged in {itrmax} iter.",
            format_g(x),
            format_g(f),
            format_g(theta),
        ));
    }
    dt_val(answer.to_f64(), lower, log)
}

#[contraction::contract]
pub fn qnchisq(p: f64, df: f64, ncp: f64, lower: bool, log: bool) -> f64 {
    const ACCU: f64 = 1e-13;
    const RACC: f64 = 4.0 * DBL_EPSILON;
    const EPS: f64 = 1e-11;
    const REPS: f64 = 1e-10;
    if p.is_nan() || df.is_nan() || ncp.is_nan() {
        return p + df + ncp;
    }
    if !finite(df) || df < 0.0 || ncp < 0.0 {
        return f64::NAN;
    }
    if let Some(boundary) = q_p01_boundaries(p, lower, log, 0.0, f64::INFINITY) {
        return boundary;
    }
    let mut pp = if log { p.exp() } else { p };
    if pp > 1.0 - DBL_EPSILON {
        return if lower { f64::INFINITY } else { 0.0 };
    }
    // Pearson's (1959) approximation starts the search.
    let b = (ncp * ncp) / (df + 3.0 * ncp);
    let c = (df + 3.0 * ncp) / (df + 2.0 * ncp);
    let ff = (df + 2.0 * ncp) / (c * c);
    let mut ux = b + c * qchisq(p, ff, lower, log);
    if ux <= 0.0 {
        ux = 1.0;
    }
    let start = ux;
    let (p, lower) = if !lower && ncp >= 80.0 {
        if pp < 1e-10 {
            precision_warning("qnchisq");
        }
        (if log { -p.exp_m1() } else { 0.5 - p + 0.5 }, true)
    } else {
        (pp, lower)
    };
    // Whether the probability at `x` lies past `target` on the side larger quantiles have.
    let beyond = |x: f64, target: f64, accuracy: (f64, f64, i32)| {
        let value = pnchisq_raw(x, df, ncp, accuracy, lower, false);
        if lower {
            value > target
        } else {
            value < target
        }
    };
    let short_of = |x: f64, target: f64, accuracy: (f64, f64, i32)| {
        let value = pnchisq_raw(x, df, ncp, accuracy, lower, false);
        if lower {
            value < target
        } else {
            value > target
        }
    };
    pp = fmin2(1.0 - DBL_EPSILON, p * (1.0 + EPS));
    while ux < f64::MAX && short_of(ux, pp, (EPS, REPS, 10_000)) {
        ux *= 2.0;
    }
    pp = p * (1.0 - EPS);
    let mut lx = fmin2(start, f64::MAX);
    while lx > DBL_MIN && beyond(lx, pp, (EPS, REPS, 10_000)) {
        lx *= 0.5;
    }
    loop {
        let nx = 0.5 * (lx + ux);
        if beyond(nx, p, (ACCU, RACC, 100_000)) {
            ux = nx;
        } else {
            lx = nx;
        }
        if !((ux - lx) / nx > ACCU) {
            break;
        }
    }
    0.5 * (ux + lx)
}

#[contraction::contract]
pub fn dnbeta(x: f64, a: f64, b: f64, ncp: f64, log: bool) -> f64 {
    const EPS: f64 = 1e-15;
    if x.is_nan() || a.is_nan() || b.is_nan() || ncp.is_nan() {
        return x + a + b + ncp;
    }
    if ncp < 0.0 || a <= 0.0 || b <= 0.0 || !finite(a) || !finite(b) || !finite(ncp) {
        return f64::NAN;
    }
    if !(0.0..=1.0).contains(&x) {
        return d0(log);
    }
    if ncp == 0.0 {
        return dbeta(x, a, b, log);
    }
    let half = 0.5 * ncp;
    let dx2 = half * x;
    let d = 0.5 * (dx2 - a - 1.0);
    let discriminant = d * d + dx2 * (a + b) - a;
    let peak = if discriminant <= 0.0 {
        0
    } else {
        let peak = (d + discriminant.sqrt()).ceil();
        if peak > 0.0 { peak as i32 } else { 0 }
    };
    let peak = f64::from(peak);
    let term = dbeta(x, a + peak, b, true);
    let weight = dpois_raw(peak, half, true);
    if x == 0.0 || !finite(term) || !finite(weight) {
        return d_exp((ld(weight) + ld(term)).to_f64(), log);
    }
    let scale = ld(weight) + ld(term);
    let mut sum = ld(1.0);
    let mut term = ld(1.0);
    let mut k = peak;
    while k > 0.0 && term > sum * ld(EPS) {
        k -= 1.0;
        term = term * ld((k + 1.0) * (k + a) / (k + a + b) / dx2);
        sum = sum + term;
    }
    term = ld(1.0);
    k = peak;
    loop {
        let q = dx2 * (k + a + b) / (k + a) / (k + 1.0);
        k += 1.0;
        term = term * ld(q);
        sum = sum + term;
        if !(term > sum * ld(EPS)) {
            break;
        }
    }
    d_exp((scale + sum.ln()).to_f64(), log)
}

#[contraction::contract]
fn pnbeta_raw(x: f64, o_x: f64, a: f64, b: f64, ncp: f64) -> LongDouble {
    const ERRMAX: f64 = 1.0e-9;
    const ITRMAX: f64 = 10_000.0;
    if ncp < 0.0 || a <= 0.0 || b <= 0.0 {
        return ld(f64::NAN);
    }
    if x < 0.0 || o_x > 1.0 || (x == 0.0 && o_x == 1.0) {
        return LongDouble::ZERO;
    }
    if x > 1.0 || o_x < 0.0 || (x == 1.0 && o_x == 0.0) {
        return ld(1.0);
    }
    let c = ncp / 2.0;
    let x0 = fmax2(c - 7.0 * c.sqrt(), 0.0).floor();
    let a0 = a + x0;
    let l_beta = lbeta(a0, b);
    let (mut temp, _, _) = bratio(a0, b, x, o_x, false);
    let log_complement = if x < 0.5 { (-x).ln_1p() } else { o_x.ln() };
    let mut gx = ld((a0 * x.ln() + b * log_complement - l_beta - a0.ln()).exp());
    let mut q = ld(if a0 > a {
        (-c + x0 * c.ln() - lgammafn(x0 + 1.0)).exp()
    } else {
        (-c).exp()
    });
    let mut sumq = ld(1.0) - q;
    let mut answer = q * ld(temp);
    let mut j = x0;
    let mut error;
    loop {
        j += 1.0;
        temp -= gx.to_f64();
        gx = gx * ld(x * (a + b + j - 1.0) / (a + j));
        q = q * ld(c / j);
        sumq = sumq - q;
        let ax = ld(temp) * q;
        answer = answer + ax;
        error = ((ld(temp) - gx) * sumq).to_f64();
        if !(error > ERRMAX && j < ITRMAX + x0) {
            break;
        }
    }
    if error > ERRMAX {
        precision_warning("pnbeta");
    }
    if j >= ITRMAX + x0 {
        convergence_warning("pnbeta");
    }
    answer
}

/// nmath's `pnbeta2`: the distribution function at `x`, with `o_x = 1 - x` passed separately so
/// that a caller near one keeps its precision.
pub(super) fn pnbeta2(x: f64, o_x: f64, a: f64, b: f64, ncp: f64, lower: bool, log: bool) -> f64 {
    let mut answer = pnbeta_raw(x, o_x, a, b, ncp);
    if lower {
        return if log {
            answer.ln().to_f64()
        } else {
            answer.to_f64()
        };
    }
    if answer > ld(1.0 - 1e-10) {
        precision_warning("pnbeta");
    }
    if answer > ld(1.0) {
        answer = ld(1.0);
    }
    let other = ld(1.0) - answer;
    if log {
        answer.ln_of_complement().to_f64()
    } else {
        other.to_f64()
    }
}

pub fn pnbeta(x: f64, a: f64, b: f64, ncp: f64, lower: bool, log: bool) -> f64 {
    if x.is_nan() || a.is_nan() || b.is_nan() || ncp.is_nan() {
        return x + a + b + ncp;
    }
    if x <= 0.0 {
        return dt0(lower, log);
    }
    if x >= 1.0 {
        return dt1(lower, log);
    }
    pnbeta2(x, 1.0 - x, a, b, ncp, lower, log)
}

#[contraction::contract]
pub fn qnbeta(p: f64, a: f64, b: f64, ncp: f64, lower: bool, log: bool) -> f64 {
    const ACCU: f64 = 1e-15;
    const EPS: f64 = 1e-14;
    if p.is_nan() || a.is_nan() || b.is_nan() || ncp.is_nan() {
        return p + a + b + ncp;
    }
    if !finite(a) || ncp < 0.0 || a <= 0.0 || b <= 0.0 {
        return f64::NAN;
    }
    if let Some(boundary) = q_p01_boundaries(p, lower, log, 0.0, 1.0) {
        return boundary;
    }
    let p = dt_qiv(p, lower, log);
    if p > 1.0 - DBL_EPSILON {
        return 1.0;
    }
    let mut pp = fmin2(1.0 - DBL_EPSILON, p * (1.0 + EPS));
    let mut ux = 0.5;
    while ux < 1.0 - DBL_EPSILON && pnbeta(ux, a, b, ncp, true, false) < pp {
        ux = 0.5 * (1.0 + ux);
    }
    pp = p * (1.0 - EPS);
    let mut lx = 0.5;
    while lx > DBL_MIN && pnbeta(lx, a, b, ncp, true, false) > pp {
        lx *= 0.5;
    }
    loop {
        let nx = 0.5 * (lx + ux);
        if pnbeta(nx, a, b, ncp, true, false) > p {
            ux = nx;
        } else {
            lx = nx;
        }
        if !((ux - lx) / nx > ACCU) {
            break;
        }
    }
    0.5 * (ux + lx)
}

#[contraction::contract]
pub fn pnt(t: f64, df: f64, ncp: f64, lower: bool, log: bool) -> f64 {
    const ITRMAX: i32 = 1000;
    const ERRMAX: f64 = 1e-12;
    if df <= 0.0 {
        return f64::NAN;
    }
    if ncp == 0.0 {
        return pt(t, df, lower, log);
    }
    if !finite(t) {
        return if t < 0.0 {
            dt0(lower, log)
        } else {
            dt1(lower, log)
        };
    }
    let (negative, tt, del) = if t >= 0.0 {
        (false, t, ncp)
    } else {
        if ncp > 40.0 && (!log || !lower) {
            return dt0(lower, log);
        }
        (true, -t, -ncp)
    };
    if df > 4e5 || del * del > 2.0 * M_LN2 * -(DBL_MIN_EXP as f64) {
        // Abramowitz and Stegun 26.7.10.
        let s = ld(1.0 / (4.0 * df));
        return pnorm(
            (ld(tt) * (ld(1.0) - s)).to_f64(),
            del,
            (ld(1.0) + ld(tt * tt * 2.0) * s).to_f64().sqrt(),
            lower != negative,
            log,
        );
    }
    let mut x = t * t;
    let mut rxb = df / (x + df);
    x /= x + df;
    let mut tnc = LongDouble::ZERO;
    if x > 0.0 {
        let lambda = del * del;
        let mut p = ld(0.5 * (-0.5 * lambda).exp());
        if p == LongDouble::ZERO {
            underflow_warning("pnt");
            range_warning("pnt");
            return dt0(lower, log);
        }
        let mut q = ld(M_SQRT_2DPI) * p * ld(del);
        let mut s = ld(0.5) - p;
        if s < ld(1e-7) {
            s = ld(-0.5 * (-0.5 * lambda).exp_m1());
        }
        let mut a = 0.5;
        let b = 0.5 * df;
        rxb = rxb.powf(b);
        let albeta = M_LN_SQRT_PI + lgammafn(b) - lgammafn(0.5 + b);
        let mut xodd = ld(pbeta(x, a, b, true, false));
        let mut godd = ld(2.0 * rxb * (a * x.ln() - albeta).exp());
        let first = b * x;
        let mut xeven = ld(if first < DBL_EPSILON {
            first
        } else {
            1.0 - rxb
        });
        let mut geven = ld(first) * ld(rxb);
        tnc = p * xodd + q * xeven;
        let mut converged = false;
        for it in 1..=ITRMAX {
            a += 1.0;
            xodd = xodd - godd;
            xeven = xeven - geven;
            godd = godd * ld(x * (a + b - 1.0) / a);
            geven = geven * ld(x * (a + b - 0.5) / (a + 0.5));
            p = p * ld(lambda / f64::from(2 * it));
            q = q * ld(lambda / f64::from(2 * it + 1));
            tnc = tnc + (p * xodd + q * xeven);
            s = s - p;
            if s < ld(-1e-10) {
                precision_warning("pnt");
                converged = true;
                break;
            }
            if s <= LongDouble::ZERO && it > 1 {
                converged = true;
                break;
            }
            let error = (ld(2.0) * s * (xodd - godd)).to_f64();
            if error.abs() < ERRMAX {
                converged = true;
                break;
            }
        }
        if !converged {
            convergence_warning("pnt");
        }
    }
    tnc = tnc + ld(pnorm(-del, 0.0, 1.0, true, false));
    let lower = lower != negative;
    if tnc > ld(1.0 - 1e-10) && lower {
        precision_warning("pnt{final}");
    }
    dt_val(fmin2(tnc.to_f64(), 1.0), lower, log)
}
