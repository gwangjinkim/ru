// SPDX-License-Identifier: GPL-2.0-or-later
//
// This file is a modified translation into Rust of GNU R's C source, and keeps its copyright
// notice:
//
// GNU R: src/library/stats/src/mAR.c (multi_burg, multi_yw)
//     Copyright (C) 1999 Martyn Plummer
//     Copyright (C) 1999-2016 The R Core Team
//
// This file is free software: you can redistribute it and/or modify it under the terms of the
// GNU General Public License as published by the Free Software Foundation, either version 2 of
// the License, or (at your option) any later version. It is distributed in the hope that it will
// be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License in LICENSE at the
// repository root.

//! Autoregressions of several series at once, behind `ar()`: Burg's method and Whittle's
//! recursion for the Yule-Walker equations.
//!
//! The sums and the matrix products run in GNU R's order, so that every digit agrees. A set of
//! coefficients has one matrix per lag, the first of them the identity.

use {
    crate::routines::{c_arguments, c_return},
    heap::object::Sexp,
    interp::{
        builtin_libraries::NativeCall,
        unwind::{R, error},
        values,
    },
    numeric::linpack::{dqrcf_, dqrdc2_},
    std::ffi::c_int,
};

const TOLERANCE: f64 = 1e-7;
const BURG_ITERATIONS: usize = 20;
const BURG_TOLERANCE: f64 = 1e-8;

/// A matrix stored by rows.
#[derive(Clone)]
struct Matrix {
    rows: usize,
    columns: usize,
    cells: Vec<f64>,
}

impl Matrix {
    fn zero(rows: usize, columns: usize) -> Matrix {
        Matrix {
            rows,
            columns,
            cells: vec![0.0; rows * columns],
        }
    }

    fn identity(size: usize) -> Matrix {
        let mut matrix = Matrix::zero(size, size);
        for index in 0..size {
            *matrix.at_mut(index, index) = 1.0;
        }
        matrix
    }

    #[contraction::contract]
    fn at(&self, row: usize, column: usize) -> f64 {
        self.cells[row * self.columns + column]
    }

    #[contraction::contract]
    fn at_mut(&mut self, row: usize, column: usize) -> &mut f64 {
        &mut self.cells[row * self.columns + column]
    }

    fn transposed(&self) -> Matrix {
        let mut result = Matrix::zero(self.columns, self.rows);
        for row in 0..self.rows {
            for column in 0..self.columns {
                *result.at_mut(column, row) = self.at(row, column);
            }
        }
        result
    }

    fn zip(&self, other: &Matrix, combine: impl Fn(f64, f64) -> f64) -> Matrix {
        Matrix {
            rows: self.rows,
            columns: self.columns,
            cells: self
                .cells
                .iter()
                .zip(&other.cells)
                .map(|(&left, &right)| combine(left, right))
                .collect(),
        }
    }

    fn plus(&self, other: &Matrix) -> Matrix {
        self.zip(other, |left, right| left + right)
    }

    fn minus(&self, other: &Matrix) -> Matrix {
        self.zip(other, |left, right| left - right)
    }

    fn divided(&self, by: f64) -> Matrix {
        let mut result = self.clone();
        for cell in &mut result.cells {
            *cell /= by;
        }
        result
    }

    #[contraction::contract]
    fn times(&self, other: &Matrix) -> Matrix {
        let mut result = Matrix::zero(self.rows, other.columns);
        for row in 0..result.rows {
            for column in 0..result.columns {
                let mut sum = 0.0;
                for inner in 0..self.columns {
                    sum += self.at(row, inner) * other.at(inner, column);
                }
                *result.at_mut(row, column) = sum;
            }
        }
        result
    }

    /// `self %*% t(other)`.
    fn times_transposed(&self, other: &Matrix) -> Matrix {
        self.times(&other.transposed())
    }

    /// The matrix whose columns are stored one after another in `cells`, as the QR routines
    /// return it.
    fn from_columns(rows: usize, columns: usize, cells: Vec<f64>) -> Matrix {
        Matrix {
            rows: columns,
            columns: rows,
            cells,
        }
        .transposed()
    }

    /// The solution `b` of `self %*% b = right`, as `qr.solve()` finds it.
    fn solve(&self, right: &Matrix) -> R<Matrix> {
        let (mut qr, mut auxiliary) = self
            .transposed()
            .decomposed("Singular matrix in qr_solve")?;
        let mut target = right.transposed();
        let mut solution = vec![0.0; self.columns * right.columns];
        let (n, rank, count) = (
            self.rows as c_int,
            self.columns as c_int,
            right.columns as c_int,
        );
        let mut info: c_int = 0;
        // SAFETY: `qr` is `n` by `rank` by columns with its auxiliary values, and the target and
        // the solution hold `count` columns of `n` and `rank` values.
        unsafe {
            dqrcf_(
                qr.cells.as_mut_ptr(),
                &n,
                &rank,
                auxiliary.as_mut_ptr(),
                target.cells.as_mut_ptr(),
                &count,
                solution.as_mut_ptr(),
                &mut info,
            );
        }
        Ok(Matrix::from_columns(self.columns, right.columns, solution))
    }

    /// The QR decomposition of the matrix whose columns are the rows of `self`, which must have
    /// full rank.
    fn decomposed(mut self, problem: &str) -> R<(Matrix, Vec<f64>)> {
        let (n, p) = (self.columns as c_int, self.rows as c_int);
        let mut rank: c_int = 0;
        let mut auxiliary = vec![0.0; self.rows];
        let mut pivot: Vec<c_int> = (1..=p).collect();
        let mut work = vec![0.0; 2 * self.rows];
        // SAFETY: the cells are `n` by `p` by columns, and the other buffers have the lengths
        // `dqrdc2` documents.
        unsafe {
            dqrdc2_(
                self.cells.as_mut_ptr(),
                &n,
                &n,
                &p,
                &TOLERANCE,
                &mut rank,
                auxiliary.as_mut_ptr(),
                pivot.as_mut_ptr(),
                work.as_mut_ptr(),
            );
        }
        if rank == p {
            Ok((self, auxiliary))
        } else {
            Err(error(problem))
        }
    }

    /// The log of the determinant's absolute value.
    fn log_determinant(&self) -> R<f64> {
        let (qr, _) = self.clone().decomposed("Singular matrix in ldet")?;
        let mut sum = 0.0;
        for index in 0..self.rows {
            sum += qr.at(index, index).abs().ln();
        }
        Ok(sum)
    }
}

/// One matrix per lag.
type Lags = Vec<Matrix>;

fn lags_of(cells: &[f64], size: usize) -> Lags {
    cells
        .chunks(size * size)
        .map(|block| Matrix {
            rows: size,
            columns: size,
            cells: block.to_vec(),
        })
        .collect()
}

/// The next order's coefficients: `own[i] - partial %*% other[order - i]`.
fn extend(own: &Lags, other: &Lags, partial: &Matrix) -> Lags {
    let size = partial.rows;
    let order = own.len();
    let zero = Matrix::zero(size, size);
    (0..=order)
        .map(|lag| {
            let opposite = other.get(order - lag).unwrap_or(&zero);
            own.get(lag)
                .unwrap_or(&zero)
                .minus(&partial.times(opposite))
        })
        .collect()
}

/// Writes the results the two methods share, and returns the chosen order: the one with the
/// smallest AIC when `use_aic` is set, and otherwise the largest.
#[contraction::contract]
unsafe fn finish(
    arguments: &[Sexp],
    first: usize,
    observations: f64,
    use_aic: bool,
    coefficients: &[Lags],
    partials: &Lags,
    variances: &Lags,
) -> R<usize> {
    let size = variances[0].rows;
    let mut aic = Vec::with_capacity(variances.len());
    for (order, variance) in variances.iter().enumerate() {
        aic.push(observations * variance.log_determinant()? + (2 * order * size * size) as f64);
    }
    let mut order = aic.len() - 1;
    if use_aic {
        order = 0;
        for (candidate, &value) in aic.iter().enumerate() {
            if value < aic[order] {
                order = candidate;
            }
        }
    }
    let write = |argument: usize, lags: &Lags| {
        let target = values::reals_mut(arguments[argument]);
        for (block, lag) in target.chunks_mut(size * size).zip(lags) {
            block.copy_from_slice(&lag.cells);
        }
    };
    write(first, &coefficients[order]);
    write(first + 1, partials);
    write(first + 2, variances);
    for (slot, value) in values::reals_mut(arguments[first + 3]).iter_mut().zip(aic) {
        *slot = value;
    }
    if let Some(slot) = values::ints_mut(arguments[first + 4]).first_mut() {
        *slot = order as i32;
    }
    Ok(order)
}

/// `.C(multi_yw, acf, n, order.max, nser, coefs, pacf, var, aic, order, use.aic)`: Whittle's
/// recursion, which runs a forward and a backward autoregression side by side.
#[contraction::contract]
pub unsafe fn multi_yw(call: &NativeCall<'_>) -> R<Sexp> {
    let arguments = c_arguments(call)?;
    let observations = f64::from(values::as_integer_scalar(arguments[1]));
    let order_max = values::as_integer_scalar(arguments[2]).max(0) as usize;
    let size = values::as_integer_scalar(arguments[3]).max(0) as usize;
    let use_aic = values::as_integer_scalar(arguments[9]) != 0;
    let covariances = values::reals(arguments[0]);
    if size == 0 || covariances.len() < (order_max + 1) * size * size {
        return Err(error("invalid autocovariances"));
    }
    let acf = lags_of(covariances, size);

    let identity = Matrix::identity(size);
    let mut forward = vec![vec![identity.clone()]];
    let mut backward = vec![identity.clone()];
    let mut partials = vec![identity.clone()];
    let mut variances: Lags = Vec::new();
    // Order 0 has GNU R's variance only when a recursion follows it.
    let mut last = (
        Matrix::zero(size, size),
        Matrix::zero(size, size),
        Matrix::zero(size, size),
    );
    for lag in 1..=order_max {
        let own = &forward[lag - 1];
        let (forward_partial, _) = whittle_step(&acf, own, &backward, lag, true)?;
        let (backward_partial, variance) = whittle_step(&acf, &backward, own, lag, false)?;
        let next_forward = extend(own, &backward, &forward_partial);
        let next_backward = extend(&backward, own, &backward_partial);
        variances.push(variance.clone());
        partials.push(forward_partial.clone());
        last = (variance, forward_partial, backward_partial);
        forward.push(next_forward);
        backward = next_backward;
    }
    let (variance, forward_partial, backward_partial) = last;
    let shrink = identity.minus(
        &backward_partial
            .transposed()
            .times_transposed(&forward_partial),
    );
    variances.push(variance.times(&shrink));
    finish(
        &arguments,
        4,
        observations,
        use_aic,
        &forward,
        &partials,
        &variances,
    )?;
    c_return(call, &arguments)
}

/// `whittle2`: the partial autoregression at `lag` in one direction, and the prediction variance
/// of the other direction one order below.
fn whittle_step(
    acf: &Lags,
    own: &Lags,
    other: &Lags,
    lag: usize,
    is_forward: bool,
) -> R<(Matrix, Matrix)> {
    let size = acf[0].rows;
    let covariance = |lag: usize| {
        if is_forward {
            acf[lag].transposed()
        } else {
            acf[lag].clone()
        }
    };
    let mut beta = Matrix::zero(size, size);
    let mut variance = Matrix::zero(size, size);
    for index in 0..lag {
        beta = beta.plus(&covariance(lag - index).times_transposed(&own[index]));
        variance = variance.plus(&covariance(index).times_transposed(&other[index]));
    }
    Ok((variance.solve(&beta)?.transposed(), variance))
}

/// `.C(multi_burg, n, resid, order.max, nser, coefs, pacf, var, aic, order, use.aic, vmethod)`:
/// Burg's method. `resid` holds the series and gets the forward residuals of the chosen order.
#[contraction::contract]
pub unsafe fn multi_burg(call: &NativeCall<'_>) -> R<Sexp> {
    let arguments = c_arguments(call)?;
    let n = values::as_integer_scalar(arguments[0]).max(0) as usize;
    let order_max = values::as_integer_scalar(arguments[2]).max(0) as usize;
    let size = values::as_integer_scalar(arguments[3]).max(0) as usize;
    let use_aic = values::as_integer_scalar(arguments[9]) != 0;
    let method = values::as_integer_scalar(arguments[10]);
    let Some(cells) = values::reals(arguments[1])
        .get(..n * size)
        .filter(|cells| !cells.is_empty() && order_max < n)
    else {
        return Err(error("invalid series"));
    };
    let series = Matrix {
        rows: size,
        columns: n,
        cells: cells.to_vec(),
    };

    let identity = Matrix::identity(size);
    let mut forward = vec![vec![identity.clone()]];
    let mut backward = vec![identity.clone()];
    let mut residuals = series.clone();
    let mut back_residuals = series.clone();
    let mut variance = residuals.times_transposed(&residuals).divided(n as f64);
    let mut variances = vec![variance.clone()];
    let mut partials = vec![Matrix::zero(size, size)];
    for order in 0..order_max {
        for row in 0..size {
            for column in (order + 1..n).rev() {
                *back_residuals.at_mut(row, column) = back_residuals.at(row, column - 1);
            }
            *residuals.at_mut(row, order) = 0.0;
            *back_residuals.at_mut(row, order) = 0.0;
        }
        let (forward_partial, backward_partial) = burg_partials(
            &residuals.times_transposed(&residuals),
            &back_residuals.times_transposed(&back_residuals),
            &residuals.times_transposed(&back_residuals),
            &variance,
        )?;
        let own = &forward[order];
        let next_forward = extend(own, &backward, &forward_partial);
        backward = extend(&backward, own, &backward_partial);
        forward.push(next_forward);

        let forward_change = forward_partial.times(&back_residuals);
        let backward_change = backward_partial.times(&residuals);
        residuals = residuals.minus(&forward_change);
        back_residuals = back_residuals.minus(&backward_change);

        variance = match method {
            1 => identity
                .minus(&forward_partial.times(&backward_partial))
                .times(&variance),
            2 => residuals
                .times_transposed(&residuals)
                .plus(&back_residuals.times_transposed(&back_residuals))
                .divided(2.0 * (n - order - 1) as f64),
            _ => return Err(error("Invalid vmethod")),
        };
        variances.push(variance.clone());
        partials.push(forward_partial);
    }
    let order = finish(
        &arguments, 4, n as f64, use_aic, &forward, &partials, &variances,
    )?;
    if use_aic {
        // The residuals of the chosen order, from the series itself.
        residuals = Matrix::zero(size, n);
        let mut lagged = Matrix::zero(size, n);
        for (lag, coefficient) in forward[order].iter().enumerate() {
            for row in 0..size {
                for column in order..n {
                    *lagged.at_mut(row, column) = series.at(row, column - lag);
                }
            }
            lagged = coefficient.times(&lagged);
            residuals = lagged.plus(&residuals);
        }
    }
    values::reals_mut(arguments[1])[..n * size].copy_from_slice(&residuals.cells);
    c_return(call, &arguments)
}

/// `burg2`: the forward and backward partial autoregressions that minimize half the log
/// determinant of the summed squares of both prediction errors, by iteration. The arguments are
/// the sums of squares and products of the residuals, and the prediction variance.
#[contraction::contract]
fn burg_partials(
    forward: &Matrix,
    backward: &Matrix,
    cross: &Matrix,
    variance: &Matrix,
) -> R<(Matrix, Matrix)> {
    let size = variance.rows;
    let cross_back = cross.transposed();
    let e = variance.solve(&cross_back)?;
    let f = variance.solve(cross)?;
    let g = variance.solve(&variance.solve(backward)?.transposed())?;
    let h = variance.solve(&variance.solve(forward)?.transposed())?;
    let mut theta = Matrix::zero(size, size);
    let mut flat = Matrix::zero(size * size, 1);
    for _ in 0..BURG_ITERATIONS {
        let forward_partial = variance.solve(&theta.transposed())?.transposed();
        let backward_partial = variance.solve(&theta)?.transposed();

        let mut errors = Matrix::zero(size, size);
        for (partial, own, other, product) in [
            (&forward_partial, forward, backward, &cross_back),
            (&backward_partial, backward, forward, cross),
        ] {
            errors = errors.plus(own);
            let explained = partial.times(product);
            errors = errors.minus(&explained).minus(&explained.transposed());
            errors = errors.plus(&partial.times(&other.times_transposed(partial)));
        }

        let gradient = errors.times(&f).plus(&e.transposed().times(&errors));
        let from_backward = errors.times(&g);
        let from_forward = errors.times(&h);
        let mut first = Matrix::zero(size * size, 1);
        let mut second = Matrix::zero(size * size, size * size);
        for i in 0..size {
            for j in 0..size {
                *first.at_mut(size * i + j, 0) = gradient.at(i, j);
                for k in 0..size {
                    for l in 0..size {
                        *second.at_mut(size * i + j, size * k + l) = f64::from(u8::from(i == k))
                            * from_backward.at(j, l)
                            + from_forward.at(i, k) * f64::from(u8::from(j == l));
                    }
                }
            }
        }
        let previous = flat;
        flat = second.solve(&first)?;
        theta.cells.copy_from_slice(&flat.cells);
        let change = previous.minus(&flat);
        let size_of_change = change.transposed().times(&second.times(&change));
        if size_of_change.cells[0] < BURG_TOLERANCE {
            return Ok((forward_partial, backward_partial));
        }
    }
    Err(error("Burg's algorithm failed to find partial correlation"))
}
