//! The BLAS routines LAPACK spends its time in, with the bits of the reference implementation
//! GNU R bundles (`src/extra/blas/blas.f`) but in cache-sized blocks and on every core.
//!
//! A sum in reference BLAS adds its terms in one fixed order, and each addition rounds. The
//! routines here add the same terms in the same order, so every result is the same to the last
//! bit. What changes is only which entries are worked on together. The reference skips a term
//! whose scale is zero in some routines, which shows for infinities and negative zeros, so the
//! columns with such a scale are worked on apart, with the skip.
//!
//! Entries of one matrix often lie between those of another (the blocks of one factorization),
//! so everything here goes through raw pointers and no reference to a whole matrix is made.

use {
    crate::{
        product::{COLS, ROWS, add_terms},
        threads,
    },
    std::ops::Range,
};

/// Terms per pass, which keeps a packed panel in the first-level cache. Even, so that the two
/// terms of a [`Terms::second`] pair stay together.
const TERMS: usize = 256;
/// Rows of packed panels per pass, for the second-level cache.
const BLOCK: usize = 8 * ROWS;
/// Rows of a triangular matrix solved or multiplied at once by the plain loops.
const TRIANGLE: usize = 48;
/// Below this many terms in all, packing costs more than it saves.
const SMALL: usize = 4_000;

/// Which triangle of a matrix a routine reads or writes.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Triangle {
    Upper,
    Lower,
}

/// The side of a product the triangular matrix is on.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Side {
    Left,
    Right,
}

/// A matrix in memory: entry `(i, j)` is at `at + i * row + j * col`.
#[derive(Clone, Copy)]
struct Grid {
    at: *mut f64,
    row: isize,
    col: isize,
}

// SAFETY: the routines give every thread entries of its own to write, and no thread reads an
// entry that another writes.
unsafe impl Send for Grid {}
// SAFETY: as above.
unsafe impl Sync for Grid {}

impl Grid {
    /// A Fortran matrix with leading dimension `ld`.
    fn new(at: *const f64, ld: usize) -> Grid {
        Grid {
            at: at.cast_mut(),
            row: 1,
            col: ld as isize,
        }
    }

    fn turned(self) -> Grid {
        Grid {
            at: self.at,
            row: self.col,
            col: self.row,
        }
    }

    fn turned_if(self, turn: bool) -> Grid {
        if turn { self.turned() } else { self }
    }

    fn entry(self, row: usize, col: usize) -> *mut f64 {
        self.at
            .wrapping_offset(row as isize * self.row + col as isize * self.col)
    }

    /// The part of the matrix from `(row, col)` on.
    fn from(self, row: usize, col: usize) -> Grid {
        Grid {
            at: self.entry(row, col),
            ..self
        }
    }

    /// The matrix with its `count` columns in reverse order.
    fn backwards(self, count: usize) -> Grid {
        Grid {
            at: self.entry(0, count.saturating_sub(1)),
            row: self.row,
            col: -self.col,
        }
    }

    unsafe fn get(self, row: usize, col: usize) -> f64 {
        // SAFETY: the caller names an entry of the matrix.
        unsafe { *self.entry(row, col) }
    }

    unsafe fn set(self, row: usize, col: usize, value: f64) {
        // SAFETY: as in `get`, and the entry is the caller's to write.
        unsafe { *self.entry(row, col) = value }
    }
}

/// The rows of each column of a result that are wanted.
#[derive(Clone, Copy)]
enum Part {
    All,
    /// Rows up to the diagonal, which column `j` meets in row `j + shift`.
    Upper {
        shift: usize,
    },
    /// Rows from that diagonal on.
    Lower {
        shift: usize,
    },
}

impl Part {
    fn rows(self, col: usize, rows: usize) -> Range<usize> {
        match self {
            Part::All => 0..rows,
            Part::Upper { shift } => 0..rows.min(col + shift + 1),
            Part::Lower { shift } => rows.min(col + shift)..rows,
        }
    }

    fn after_column(self, first: usize) -> Part {
        match self {
            Part::All => Part::All,
            Part::Upper { shift } => Part::Upper {
                shift: shift + first,
            },
            Part::Lower { shift } => Part::Lower {
                shift: shift + first,
            },
        }
    }
}

/// `result[i, j] += (scale * right[j, t]) * left[i, t]` for each term `t` in ascending order,
/// each product and each sum rounded (or fused, where GNU R's compiler fuses them).
#[derive(Clone, Copy)]
struct Terms {
    rows: usize,
    cols: usize,
    terms: usize,
    left: Grid,
    right: Grid,
    /// Every term is followed by one of these two, `dsyr2k`'s. The skip then takes both to be
    /// zero.
    second: Option<(Grid, Grid)>,
    scale: f64,
    part: Part,
    /// Whether the reference leaves out a term whose `right` is zero.
    skips: bool,
    result: Grid,
}

impl Terms {
    fn count(&self) -> usize {
        self.terms * if self.second.is_some() { 2 } else { 1 }
    }

    fn left(&self, row: usize, term: usize) -> *mut f64 {
        match self.second {
            None => self.left.entry(row, term),
            Some((second, _)) if term % 2 == 1 => second.entry(row, term / 2),
            Some(_) => self.left.entry(row, term / 2),
        }
    }

    fn right(&self, col: usize, term: usize) -> *mut f64 {
        match self.second {
            None => self.right.entry(col, term),
            Some((_, second)) if term % 2 == 1 => second.entry(col, term / 2),
            Some(_) => self.right.entry(col, term / 2),
        }
    }

    unsafe fn skipped(&self, col: usize, term: usize) -> bool {
        // SAFETY: the caller names a term of a column.
        unsafe {
            self.skips
                && *self.right(col, term) == 0.0
                && (self.second.is_none() || *self.right(col, term ^ 1) == 0.0)
        }
    }

    /// Adds the terms on every core when there are enough.
    unsafe fn add_on_all(self) {
        let work = self
            .rows
            .saturating_mul(self.cols)
            .saturating_mul(self.count());
        let threads = if work < 5 * threads::cheap() {
            1
        } else {
            threads::available()
        };
        if threads == 1 {
            // SAFETY: the caller's.
            return unsafe { self.add() };
        }
        let even = matches!(self.part, Part::All);
        if even && self.rows > 2 * self.cols {
            // SAFETY: the caller's, and the pieces share no entry of the result.
            in_pieces(self.rows, threads * 2, ROWS, |rows| unsafe {
                self.some_rows(rows).add();
            });
            return;
        }
        // The columns of a triangle differ in work, so there it takes more pieces.
        let pieces = threads * if even { 2 } else { 6 };
        // SAFETY: as above.
        in_pieces(self.cols, pieces, COLS, |cols| unsafe {
            self.some_cols(cols).add();
        });
    }

    fn some_rows(self, rows: Range<usize>) -> Terms {
        Terms {
            rows: rows.len(),
            left: self.left.from(rows.start, 0),
            second: self
                .second
                .map(|(left, right)| (left.from(rows.start, 0), right)),
            result: self.result.from(rows.start, 0),
            ..self
        }
    }

    fn some_cols(self, cols: Range<usize>) -> Terms {
        Terms {
            cols: cols.len(),
            right: self.right.from(cols.start, 0),
            second: self
                .second
                .map(|(left, right)| (left, right.from(cols.start, 0))),
            result: self.result.from(0, cols.start),
            part: self.part.after_column(cols.start),
            ..self
        }
    }

    /// Adds the terms on this thread.
    unsafe fn add(&self) {
        if self.rows == 0 || self.cols == 0 || self.terms == 0 {
            return;
        }
        let count = self.count();
        if self.rows < 4 || self.rows * self.cols * count < SMALL {
            // SAFETY: the caller's.
            return unsafe { self.add_plainly() };
        }
        let height = self.rows.min(BLOCK).next_multiple_of(ROWS);
        let mut panels = vec![[0.0; ROWS]; TERMS.min(count) * height / ROWS];
        let mut scales = [[0.0; COLS]; TERMS];
        let mut full = Vec::with_capacity(self.cols);
        let mut gapped = Vec::new();
        for start in (0..count).step_by(TERMS) {
            let terms = start..count.min(start + TERMS);
            let length = terms.len();
            full.clear();
            gapped.clear();
            for col in 0..self.cols {
                // SAFETY: the caller's.
                let skipped = if self.skips {
                    terms
                        .clone()
                        .filter(|&term| unsafe { self.skipped(col, term) })
                        .count()
                } else {
                    0
                };
                if skipped == 0 {
                    full.push(col);
                } else if skipped < length {
                    gapped.push(col);
                }
            }
            if full.is_empty() && gapped.is_empty() {
                continue;
            }
            for top in (0..self.rows).step_by(BLOCK) {
                let bottom = self.rows.min(top + BLOCK);
                let panel_tops = || (top..bottom).step_by(ROWS);
                for (panel, first) in panels.chunks_exact_mut(length).zip(panel_tops()) {
                    let height = ROWS.min(bottom - first);
                    for (line, term) in panel.iter_mut().zip(terms.clone()) {
                        for (row, value) in line[..height].iter_mut().enumerate() {
                            // SAFETY: an entry of the left operand.
                            *value = unsafe { *self.left(first + row, term) };
                        }
                        line[height..].fill(0.0);
                    }
                }
                for cols in full.chunks(COLS) {
                    if cols.iter().all(|&col| {
                        let wanted = self.part.rows(col, self.rows);
                        wanted.start >= bottom || wanted.end <= top
                    }) {
                        continue;
                    }
                    for (line, term) in scales[..length].iter_mut().zip(terms.clone()) {
                        for (value, &col) in line.iter_mut().zip(cols) {
                            // SAFETY: an entry of the right operand.
                            *value = self.scale * unsafe { *self.right(col, term) };
                        }
                        line[cols.len()..].fill(0.0);
                    }
                    for (panel, first) in panels.chunks_exact(length).zip(panel_tops()) {
                        let last = bottom.min(first + ROWS);
                        // SAFETY: the rows wanted of these columns are the caller's to write.
                        unsafe { self.add_panel(panel, &scales[..length], cols, first..last) };
                    }
                }
                for &col in &gapped {
                    let wanted = self.part.rows(col, self.rows);
                    for (panel, first) in panels.chunks_exact(length).zip(panel_tops()) {
                        let rows =
                            wanted.start.max(first)..wanted.end.min(bottom.min(first + ROWS));
                        if rows.is_empty() {
                            continue;
                        }
                        let mut sums = [0.0; ROWS];
                        for row in rows.clone() {
                            // SAFETY: as above.
                            sums[row - first] = unsafe { self.result.get(row, col) };
                        }
                        for (line, term) in panel.iter().zip(terms.clone()) {
                            // SAFETY: a term of the column.
                            if unsafe { !self.skipped(col, term) } {
                                // SAFETY: as above.
                                let scale = self.scale * unsafe { *self.right(col, term) };
                                add_scaled(&mut sums, scale, line);
                            }
                        }
                        for row in rows {
                            // SAFETY: as above.
                            unsafe { self.result.set(row, col, sums[row - first]) };
                        }
                    }
                }
            }
        }
    }

    unsafe fn add_panel(
        &self,
        panel: &[[f64; ROWS]],
        scales: &[[f64; COLS]],
        cols: &[usize],
        rows: Range<usize>,
    ) {
        let mut sums = [[0.0; ROWS]; COLS];
        let wanted = |col: usize| {
            let wanted = self.part.rows(col, self.rows);
            wanted.start.max(rows.start)..wanted.end.min(rows.end)
        };
        for (sums, &col) in sums.iter_mut().zip(cols) {
            for row in wanted(col) {
                // SAFETY: the caller's.
                sums[row - rows.start] = unsafe { self.result.get(row, col) };
            }
        }
        add_terms(panel, scales, &mut sums);
        for (sums, &col) in sums.iter().zip(cols) {
            for row in wanted(col) {
                // SAFETY: the caller's.
                unsafe { self.result.set(row, col, sums[row - rows.start]) };
            }
        }
    }

    /// The loops of the reference, for a small product.
    unsafe fn add_plainly(&self) {
        for col in 0..self.cols {
            let rows = self.part.rows(col, self.rows);
            for term in 0..self.count() {
                // SAFETY: the caller's.
                unsafe {
                    if self.skipped(col, term) {
                        continue;
                    }
                    let scale = self.scale * *self.right(col, term);
                    let step = self.left.row;
                    let left = self.left(rows.start, term);
                    add_column(
                        rows.len(),
                        scale,
                        left,
                        step,
                        self.result.entry(rows.start, col),
                        self.result.row,
                    );
                }
            }
        }
    }
}

#[contraction::contract]
#[inline(always)]
fn add_scaled(sums: &mut [f64; ROWS], scale: f64, line: &[f64; ROWS]) {
    for (sum, &value) in sums.iter_mut().zip(line) {
        *sum += value * scale;
    }
}

/// `to += scale * from` for `count` entries.
#[contraction::contract]
#[inline]
unsafe fn add_column(
    count: usize,
    scale: f64,
    from: *const f64,
    from_step: isize,
    to: *mut f64,
    to_step: isize,
) {
    // SAFETY: the caller names `count` entries of each, and none of the first is among the second.
    unsafe {
        if from_step == 1 && to_step == 1 {
            let from = std::slice::from_raw_parts(from, count);
            let to = std::slice::from_raw_parts_mut(to, count);
            for (sum, &value) in to.iter_mut().zip(from) {
                *sum += value * scale;
            }
            return;
        }
        for index in 0..count as isize {
            let to = to.offset(index * to_step);
            *to += *from.offset(index * from_step) * scale;
        }
    }
}

/// Calls `work` for the ranges that `count` splits into, whole multiples of `unit`, on every
/// core.
fn in_pieces(count: usize, pieces: usize, unit: usize, work: impl Fn(Range<usize>) + Sync) {
    let size = count.div_ceil(pieces.max(1)).next_multiple_of(unit).max(1);
    threads::for_each(count.div_ceil(size), |index| {
        let start = index * size;
        work(start..count.min(start + size));
    });
}

/// `alpha * total + beta * old`, and `alpha * total` when `beta` is zero. Where products are
/// fused, the Fortran compiler fuses the one with `beta`.
#[inline(always)]
fn combined(alpha: f64, total: f64, beta: f64, old: f64) -> f64 {
    if beta == 0.0 {
        alpha * total
    } else if FUSED {
        beta.mul_add(old, alpha * total)
    } else {
        alpha * total + beta * old
    }
}

/// Whether GNU R's compiler fuses products with sums.
const FUSED: bool = cfg!(any(
    fused_products,
    all(target_os = "macos", target_arch = "aarch64")
));

/// `result = alpha * totals + beta * result`, each total summed from zero: the products of
/// transposed matrices.
#[allow(clippy::too_many_arguments)]
unsafe fn totals(
    rows: usize,
    cols: usize,
    terms: usize,
    left: Grid,
    right: Grid,
    alpha: f64,
    beta: f64,
    part: Part,
    result: Grid,
) {
    /// Columns whose totals are kept at once.
    const HELD: usize = 32;
    let some = |cols: Range<usize>| {
        let mut held = vec![0.0; rows * HELD.min(cols.len())];
        for first in cols.clone().step_by(HELD) {
            let count = HELD.min(cols.end - first);
            let held = &mut held[..rows * count];
            held.fill(0.0);
            let part = part.after_column(first);
            let totals = Terms {
                rows,
                cols: count,
                terms,
                left,
                right: right.from(first, 0),
                second: None,
                scale: 1.0,
                part,
                skips: false,
                result: Grid::new(held.as_ptr(), rows),
            };
            // SAFETY: the caller's; the totals are this function's own.
            unsafe { totals.add() };
            for (col, held) in held.chunks_exact(rows).enumerate() {
                for row in part.rows(col, rows) {
                    // SAFETY: the caller's.
                    unsafe {
                        let entry = result.entry(row, first + col);
                        *entry = combined(alpha, held[row], beta, *entry);
                    }
                }
            }
        }
    };
    if rows == 0 {
        return;
    }
    if rows.saturating_mul(cols).saturating_mul(terms) < 5 * threads::cheap() {
        some(0..cols);
    } else {
        in_pieces(cols, threads::available() * 4, COLS, some);
    }
}

/// `result = beta * result` over the wanted rows, which also clears NaN when `beta` is zero.
unsafe fn scale(rows: usize, cols: usize, beta: f64, part: Part, result: Grid) {
    if beta == 1.0 {
        return;
    }
    for col in 0..cols {
        for row in part.rows(col, rows) {
            // SAFETY: the caller's.
            unsafe {
                let entry = result.entry(row, col);
                *entry = if beta == 0.0 { 0.0 } else { beta * *entry };
            }
        }
    }
}

/// `dgemm`: `c = alpha * op(a) * op(b) + beta * c`, where `op` turns the matrix or leaves it.
///
/// # Safety
///
/// The pointers and dimensions are those of three Fortran matrices, and `c` shares no entry
/// with the others.
#[allow(clippy::too_many_arguments)]
pub unsafe fn dgemm(
    turn_a: bool,
    turn_b: bool,
    m: usize,
    n: usize,
    k: usize,
    alpha: f64,
    a: *const f64,
    lda: usize,
    b: *const f64,
    ldb: usize,
    beta: f64,
    c: *mut f64,
    ldc: usize,
) {
    if m == 0 || n == 0 || ((alpha == 0.0 || k == 0) && beta == 1.0) {
        return;
    }
    let (a, b, c) = (Grid::new(a, lda), Grid::new(b, ldb), Grid::new(c, ldc));
    // SAFETY: the caller's.
    unsafe {
        if alpha == 0.0 {
            return scale(m, n, beta, Part::All, c);
        }
        let left = a.turned_if(turn_a);
        let right = b.turned_if(!turn_b);
        if turn_a {
            return totals(m, n, k, left, right, alpha, beta, Part::All, c);
        }
        scale(m, n, beta, Part::All, c);
        let terms = Terms {
            rows: m,
            cols: n,
            terms: k,
            left,
            right,
            second: None,
            scale: alpha,
            part: Part::All,
            skips: false,
            result: c,
        };
        terms.add_on_all();
    }
}

/// `dsyrk`: a triangle of `c = alpha * a * a' + beta * c`, or of `alpha * a' * a + beta * c`.
///
/// # Safety
///
/// As for [`dgemm`].
#[allow(clippy::too_many_arguments)]
pub unsafe fn dsyrk(
    triangle: Triangle,
    turn: bool,
    n: usize,
    k: usize,
    alpha: f64,
    a: *const f64,
    lda: usize,
    beta: f64,
    c: *mut f64,
    ldc: usize,
) {
    if n == 0 || ((alpha == 0.0 || k == 0) && beta == 1.0) {
        return;
    }
    let part = part_of(triangle);
    let c = Grid::new(c, ldc);
    let a = Grid::new(a, lda).turned_if(turn);
    // SAFETY: the caller's.
    unsafe {
        if alpha == 0.0 {
            return scale(n, n, beta, part, c);
        }
        if turn {
            return totals(n, n, k, a, a, alpha, beta, part, c);
        }
        scale(n, n, beta, part, c);
        let terms = Terms {
            rows: n,
            cols: n,
            terms: k,
            left: a,
            right: a,
            second: None,
            scale: alpha,
            part,
            skips: true,
            result: c,
        };
        terms.add_on_all();
    }
}

fn part_of(triangle: Triangle) -> Part {
    match triangle {
        Triangle::Upper => Part::Upper { shift: 0 },
        Triangle::Lower => Part::Lower { shift: 0 },
    }
}

/// `dsyr2k`: a triangle of `c = alpha * a * b' + alpha * b * a' + beta * c`, or of the same with
/// the first of each product turned instead.
///
/// # Safety
///
/// As for [`dgemm`].
#[allow(clippy::too_many_arguments)]
pub unsafe fn dsyr2k(
    triangle: Triangle,
    turn: bool,
    n: usize,
    k: usize,
    alpha: f64,
    a: *const f64,
    lda: usize,
    b: *const f64,
    ldb: usize,
    beta: f64,
    c: *mut f64,
    ldc: usize,
) {
    if n == 0 || ((alpha == 0.0 || k == 0) && beta == 1.0) {
        return;
    }
    let part = part_of(triangle);
    let (a, b, c) = (Grid::new(a, lda), Grid::new(b, ldb), Grid::new(c, ldc));
    // SAFETY: the caller's.
    unsafe {
        if alpha == 0.0 {
            return scale(n, n, beta, part, c);
        }
        if turn {
            for col in 0..n {
                for row in part.rows(col, n) {
                    let (first, second) = two_totals(k, a, b, row, col);
                    let old = c.get(row, col);
                    c.set(row, col, both(alpha, first, second, beta, old));
                }
            }
            return;
        }
        scale(n, n, beta, part, c);
        let terms = Terms {
            rows: n,
            cols: n,
            terms: k,
            left: a,
            right: b,
            second: Some((b, a)),
            scale: alpha,
            part,
            skips: true,
            result: c,
        };
        terms.add_on_all();
    }
}

#[contraction::contract]
unsafe fn two_totals(terms: usize, a: Grid, b: Grid, row: usize, col: usize) -> (f64, f64) {
    let (mut first, mut second) = (0.0, 0.0);
    for term in 0..terms {
        // SAFETY: the caller's.
        unsafe {
            first += a.get(term, row) * b.get(term, col);
            second += b.get(term, row) * a.get(term, col);
        }
    }
    (first, second)
}

/// `beta * old + alpha * first + alpha * second`, or without `old` when `beta` is zero. The
/// Fortran compiler rounds the products with `alpha`.
#[inline(always)]
fn both(alpha: f64, first: f64, second: f64, beta: f64, old: f64) -> f64 {
    let (first, second) = (alpha * first, alpha * second);
    if beta == 0.0 {
        first + second
    } else if FUSED {
        beta.mul_add(old, first) + second
    } else {
        beta * old + first + second
    }
}

/// The order in which a triangular routine takes the blocks of its triangle.
fn blocks(count: usize, forward: bool) -> impl Iterator<Item = Range<usize>> {
    let blocks = count.div_ceil(TRIANGLE);
    (0..blocks).map(move |index| {
        // The blocks keep their places in either order.
        let index = if forward { index } else { blocks - 1 - index };
        index * TRIANGLE..count.min((index + 1) * TRIANGLE)
    })
}

/// `dtrsm`: solves `op(a) * x = alpha * b` (or `x * op(a) = alpha * b`) for a triangular `a`,
/// and leaves `x` in `b`.
///
/// # Safety
///
/// As for [`dgemm`], with `b` in the place of `c`.
#[allow(clippy::too_many_arguments)]
pub unsafe fn dtrsm(
    side: Side,
    triangle: Triangle,
    turn: bool,
    unit: bool,
    m: usize,
    n: usize,
    alpha: f64,
    a: *const f64,
    lda: usize,
    b: *mut f64,
    ldb: usize,
) {
    // SAFETY: the caller's.
    unsafe {
        triangular(
            side,
            m,
            n,
            alpha,
            Grid::new(b, ldb),
            |rows, cols, b| match side {
                Side::Left => solve_left(
                    triangle,
                    turn,
                    unit,
                    rows,
                    cols,
                    alpha,
                    Grid::new(a, lda),
                    b,
                ),
                Side::Right => solve_right(
                    triangle,
                    turn,
                    unit,
                    rows,
                    cols,
                    alpha,
                    Grid::new(a, lda),
                    b,
                ),
            },
        );
    }
}

/// `dtrmm`: `b = alpha * op(a) * b` (or `alpha * b * op(a)`) for a triangular `a`.
///
/// # Safety
///
/// As for [`dtrsm`].
#[allow(clippy::too_many_arguments)]
pub unsafe fn dtrmm(
    side: Side,
    triangle: Triangle,
    turn: bool,
    unit: bool,
    m: usize,
    n: usize,
    alpha: f64,
    a: *const f64,
    lda: usize,
    b: *mut f64,
    ldb: usize,
) {
    // SAFETY: the caller's.
    unsafe {
        triangular(
            side,
            m,
            n,
            alpha,
            Grid::new(b, ldb),
            |rows, cols, b| match side {
                Side::Left => multiply_left(
                    triangle,
                    turn,
                    unit,
                    rows,
                    cols,
                    alpha,
                    Grid::new(a, lda),
                    b,
                ),
                Side::Right => multiply_right(
                    triangle,
                    turn,
                    unit,
                    rows,
                    cols,
                    alpha,
                    Grid::new(a, lda),
                    b,
                ),
            },
        );
    }
}

/// Calls `work` for parts of `b` that do not depend on each other: columns when the triangle is
/// on the left, rows when it is on the right.
unsafe fn triangular(
    side: Side,
    m: usize,
    n: usize,
    alpha: f64,
    b: Grid,
    work: impl Fn(usize, usize, Grid),
) {
    if m == 0 || n == 0 {
        return;
    }
    if alpha == 0.0 {
        // SAFETY: the caller's.
        return unsafe { scale(m, n, 0.0, Part::All, b) };
    }
    /// The work holds pointers to matrices that every thread may read.
    struct Shared<W>(W);
    // SAFETY: each call writes a part of `b` of its own and reads the triangle.
    unsafe impl<W> Sync for Shared<W> {}
    impl<W: Fn(usize, usize, Grid)> Shared<W> {
        fn call(&self, rows: usize, cols: usize, b: Grid) {
            (self.0)(rows, cols, b);
        }
    }
    let (order, count) = match side {
        Side::Left => (m, n),
        Side::Right => (n, m),
    };
    if order.saturating_mul(order).saturating_mul(count) < 10 * threads::cheap() {
        return work(m, n, b);
    }
    let work = Shared(work);
    let pieces = threads::available() * 2;
    match side {
        Side::Left => in_pieces(n, pieces, COLS, |cols| {
            work.call(m, cols.len(), b.from(0, cols.start));
        }),
        Side::Right => in_pieces(m, pieces, ROWS, |rows| {
            work.call(rows.len(), n, b.from(rows.start, 0));
        }),
    }
}

/// Everything a triangular routine adds to a block of `b` from the rest of it.
#[allow(clippy::too_many_arguments)]
unsafe fn add_rest(
    rows: usize,
    cols: usize,
    terms: usize,
    left: Grid,
    right: Grid,
    scale: f64,
    skips: bool,
    result: Grid,
) {
    let terms = Terms {
        rows,
        cols,
        terms,
        left,
        right,
        second: None,
        scale,
        part: Part::All,
        skips,
        result,
    };
    // SAFETY: the caller's.
    unsafe { terms.add() };
}

unsafe fn scale_column(rows: usize, by: f64, b: Grid, col: usize) {
    for row in 0..rows {
        // SAFETY: the caller's.
        unsafe { b.set(row, col, by * b.get(row, col)) };
    }
}

#[allow(clippy::too_many_arguments)]
unsafe fn solve_left(
    triangle: Triangle,
    turn: bool,
    unit: bool,
    m: usize,
    n: usize,
    alpha: f64,
    a: Grid,
    b: Grid,
) {
    let upper = triangle == Triangle::Upper;
    // SAFETY: the caller's, throughout.
    unsafe {
        if turn && !upper {
            // Each row takes the terms next to it first, so no block can go ahead of another.
            // The entries of a row are independent, and are summed together.
            let mut totals = vec![0.0; n];
            for row in (0..m).rev() {
                for (col, total) in totals.iter_mut().enumerate() {
                    *total = alpha * b.get(row, col);
                }
                let next = row + 1;
                add_rest(
                    n,
                    1,
                    m - next,
                    b.from(next, 0).turned(),
                    a.from(next, row).turned(),
                    -1.0,
                    false,
                    Grid::new(totals.as_ptr(), n),
                );
                for (col, &total) in totals.iter().enumerate() {
                    let solved = if unit { total } else { total / a.get(row, row) };
                    b.set(row, col, solved);
                }
            }
            return;
        }
        if alpha != 1.0 {
            for col in 0..n {
                scale_column(m, alpha, b, col);
            }
        }
        let forward = turn == upper;
        for block in blocks(m, forward) {
            for col in 0..n {
                if turn {
                    solve_dots(block.clone(), unit, a, b, col);
                } else if forward {
                    for row in block.clone() {
                        solve_step(row, row + 1..block.end, unit, a, b, col);
                    }
                } else {
                    for row in block.clone().rev() {
                        solve_step(row, block.start..row, unit, a, b, col);
                    }
                }
            }
            let solved = b.from(block.start, 0);
            let size = block.len();
            if turn {
                // Rows below, whose terms come from the solved rows in order.
                add_rest(
                    m - block.end,
                    n,
                    size,
                    a.from(block.start, block.end).turned(),
                    solved.turned(),
                    -1.0,
                    false,
                    b.from(block.end, 0),
                );
            } else if forward {
                add_rest(
                    m - block.end,
                    n,
                    size,
                    a.from(block.end, block.start),
                    solved.turned(),
                    -1.0,
                    true,
                    b.from(block.end, 0),
                );
            } else {
                add_rest(
                    block.start,
                    n,
                    size,
                    a.from(0, block.start).backwards(size),
                    solved.turned().backwards(size),
                    -1.0,
                    true,
                    b,
                );
            }
        }
    }
}

/// Solves one entry and takes it out of the `others` in the block.
unsafe fn solve_step(row: usize, others: Range<usize>, unit: bool, a: Grid, b: Grid, col: usize) {
    // SAFETY: the caller's.
    unsafe {
        let mut value = b.get(row, col);
        if value == 0.0 {
            return;
        }
        if !unit {
            value /= a.get(row, row);
            b.set(row, col, value);
        }
        add_column(
            others.len(),
            -value,
            a.entry(others.start, row),
            1,
            b.entry(others.start, col),
            1,
        );
    }
}

/// Solves the rows of a block of a turned upper triangle, each from the solved ones above it.
#[contraction::contract]
unsafe fn solve_dots(block: Range<usize>, unit: bool, a: Grid, b: Grid, col: usize) {
    for row in block.clone() {
        // SAFETY: the caller's.
        unsafe {
            let mut total = b.get(row, col);
            for term in block.start..row {
                total -= a.get(term, row) * b.get(term, col);
            }
            if !unit {
                total /= a.get(row, row);
            }
            b.set(row, col, total);
        }
    }
}

#[allow(clippy::too_many_arguments)]
unsafe fn solve_right(
    triangle: Triangle,
    turn: bool,
    unit: bool,
    m: usize,
    n: usize,
    alpha: f64,
    a: Grid,
    b: Grid,
) {
    let upper = triangle == Triangle::Upper;
    // SAFETY: the caller's, throughout.
    unsafe {
        if !turn && !upper {
            // Each column takes the terms next to it first, so it goes one column at a time.
            for col in (0..n).rev() {
                if alpha != 1.0 {
                    scale_column(m, alpha, b, col);
                }
                let next = col + 1;
                add_rest(
                    m,
                    1,
                    n - next,
                    b.from(0, next),
                    a.from(next, col).turned(),
                    -1.0,
                    true,
                    b.from(0, col),
                );
                if !unit {
                    scale_column(m, 1.0 / a.get(col, col), b, col);
                }
            }
            return;
        }
        if !turn && alpha != 1.0 {
            for col in 0..n {
                scale_column(m, alpha, b, col);
            }
        }
        // A turned triangle is read by rows, so its scales are found the other way around.
        let scales = a.turned_if(!turn);
        let forward = turn != upper;
        for block in blocks(n, forward) {
            let size = block.len();
            let step = |col: usize, others: Range<usize>| {
                if !unit {
                    scale_column(m, 1.0 / a.get(col, col), b, col);
                }
                for other in others {
                    let by = scales.get(other, col);
                    if by != 0.0 {
                        add_column(m, -by, b.entry(0, col), 1, b.entry(0, other), 1);
                    }
                }
            };
            if forward {
                for col in block.clone() {
                    step(col, col + 1..block.end);
                }
                add_rest(
                    m,
                    n - block.end,
                    size,
                    b.from(0, block.start),
                    scales.from(block.end, block.start),
                    -1.0,
                    true,
                    b.from(0, block.end),
                );
            } else {
                for col in block.clone().rev() {
                    step(col, block.start..col);
                }
                add_rest(
                    m,
                    block.start,
                    size,
                    b.from(0, block.start).backwards(size),
                    scales.from(0, block.start).backwards(size),
                    -1.0,
                    true,
                    b,
                );
            }
            if turn && alpha != 1.0 {
                for col in block {
                    scale_column(m, alpha, b, col);
                }
            }
        }
    }
}

#[allow(clippy::too_many_arguments)]
unsafe fn multiply_left(
    triangle: Triangle,
    turn: bool,
    unit: bool,
    m: usize,
    n: usize,
    alpha: f64,
    a: Grid,
    b: Grid,
) {
    let upper = triangle == Triangle::Upper;
    let forward = turn != upper;
    // SAFETY: the caller's, throughout.
    unsafe {
        for block in blocks(m, forward) {
            let size = block.len();
            let old = b.from(block.start, 0).turned();
            if !turn {
                // The rows already done take the terms of this block's old entries.
                if upper {
                    let left = a.from(0, block.start);
                    add_rest(block.start, n, size, left, old, alpha, true, b);
                } else {
                    add_rest(
                        m - block.end,
                        n,
                        size,
                        a.from(block.end, block.start).backwards(size),
                        old.backwards(size),
                        alpha,
                        true,
                        b.from(block.end, 0),
                    );
                }
                for col in 0..n {
                    let step = |row: usize, others: Range<usize>| {
                        let value = b.get(row, col);
                        if value == 0.0 {
                            return;
                        }
                        let value = alpha * value;
                        let from = a.entry(others.start, row);
                        let to = b.entry(others.start, col);
                        add_column(others.len(), value, from, 1, to, 1);
                        let done = if unit { value } else { value * a.get(row, row) };
                        b.set(row, col, done);
                    };
                    if upper {
                        block.clone().for_each(|row| step(row, block.start..row));
                    } else {
                        let rows = block.clone().rev();
                        rows.for_each(|row| step(row, row + 1..block.end));
                    }
                }
                continue;
            }
            // A turned triangle: each entry sums its own term, then the others in order.
            let mut held = vec![0.0; size * n];
            for (col, held) in held.chunks_exact_mut(size).enumerate() {
                for (row, held) in block.clone().zip(held) {
                    let value = b.get(row, col);
                    *held = if unit { value } else { value * a.get(row, row) };
                }
            }
            let own = Grid::new(held.as_ptr(), size);
            if upper {
                let left = a.from(0, block.start).turned();
                add_rest(size, n, block.start, left, b.turned(), 1.0, false, own);
            }
            for col in 0..n {
                for row in block.clone() {
                    let others = if upper {
                        block.start..row
                    } else {
                        row + 1..block.end
                    };
                    add_dot(others, a, row, b, col, own.entry(row - block.start, col));
                }
            }
            if !upper {
                let left = a.from(block.end, block.start).turned();
                let right = b.from(block.end, 0).turned();
                add_rest(size, n, m - block.end, left, right, 1.0, false, own);
            }
            for col in 0..n {
                for row in block.clone() {
                    b.set(row, col, alpha * own.get(row - block.start, col));
                }
            }
        }
    }
}

#[contraction::contract]
unsafe fn add_dot(terms: Range<usize>, a: Grid, row: usize, b: Grid, col: usize, total: *mut f64) {
    // SAFETY: the caller's.
    unsafe {
        let mut sum = *total;
        for term in terms {
            sum += a.get(term, row) * b.get(term, col);
        }
        *total = sum;
    }
}

#[allow(clippy::too_many_arguments)]
unsafe fn multiply_right(
    triangle: Triangle,
    turn: bool,
    unit: bool,
    m: usize,
    n: usize,
    alpha: f64,
    a: Grid,
    b: Grid,
) {
    let upper = triangle == Triangle::Upper;
    let scales = a.turned_if(!turn);
    // SAFETY: the caller's, throughout.
    unsafe {
        let add = |from: usize, to: usize| {
            let by = scales.get(to, from);
            if by != 0.0 {
                add_column(m, alpha * by, b.entry(0, from), 1, b.entry(0, to), 1);
            }
        };
        let own = |col: usize| {
            let by = if unit { alpha } else { alpha * a.get(col, col) };
            if by != 1.0 {
                scale_column(m, by, b, col);
            }
        };
        let rest = |cols: Range<usize>, terms: Range<usize>, backwards: bool| {
            let count = terms.len();
            let mut left = b.from(0, terms.start);
            let mut right = scales.from(cols.start, terms.start);
            if backwards {
                (left, right) = (left.backwards(count), right.backwards(count));
            }
            let result = b.from(0, cols.start);
            add_rest(m, cols.len(), count, left, right, alpha, true, result);
        };
        for block in blocks(n, turn == upper) {
            let size = block.len();
            if turn {
                // The columns already done take the terms of this block's old columns.
                if upper {
                    rest(0..block.start, block.clone(), false);
                    for from in block.clone() {
                        (block.start..from).for_each(|to| add(from, to));
                        own(from);
                    }
                } else {
                    rest(block.end..n, block.clone(), true);
                    for from in block.clone().rev() {
                        (from + 1..block.end).for_each(|to| add(from, to));
                        own(from);
                    }
                }
                continue;
            }
            // Each column is scaled, then takes the others in order, all of them still old.
            let mut held = vec![0.0; m * size];
            for (col, held) in block.clone().zip(held.chunks_exact_mut(m)) {
                let by = if unit { alpha } else { alpha * a.get(col, col) };
                for (row, held) in held.iter_mut().enumerate() {
                    *held = by * b.get(row, col);
                }
            }
            let own = Grid::new(held.as_ptr(), m);
            let rest = |terms: Range<usize>| {
                let left = b.from(0, terms.start);
                let right = scales.from(block.start, terms.start);
                add_rest(m, size, terms.len(), left, right, alpha, true, own);
            };
            if upper {
                rest(0..block.start);
            }
            for col in block.clone() {
                let others = if upper {
                    block.start..col
                } else {
                    col + 1..block.end
                };
                for from in others {
                    let by = scales.get(col, from);
                    if by != 0.0 {
                        let to = own.entry(0, col - block.start);
                        add_column(m, alpha * by, b.entry(0, from), 1, to, 1);
                    }
                }
            }
            if !upper {
                rest(block.end..n);
            }
            for (col, held) in block.clone().zip(held.chunks_exact(m)) {
                for (row, &held) in held.iter().enumerate() {
                    b.set(row, col, held);
                }
            }
        }
    }
}

/// `dgemv`: `y = alpha * op(a) * x + beta * y`.
///
/// # Safety
///
/// The pointers, dimensions and steps are those of a Fortran matrix and two vectors, and `y`
/// shares no entry with the others. A vector with a negative step starts at its far end.
#[allow(clippy::too_many_arguments)]
pub unsafe fn dgemv(
    turn: bool,
    m: usize,
    n: usize,
    alpha: f64,
    a: *const f64,
    lda: usize,
    x: *const f64,
    x_step: isize,
    beta: f64,
    y: *mut f64,
    y_step: isize,
) {
    if m == 0 || n == 0 || (alpha == 0.0 && beta == 1.0) {
        return;
    }
    let (x_count, y_count) = if turn { (m, n) } else { (n, m) };
    let a = Grid::new(a, lda);
    // SAFETY: the caller's, throughout.
    unsafe {
        let y = vector(y, y_count, y_step);
        scale(y_count, 1, beta, Part::All, y);
        if alpha == 0.0 {
            return;
        }
        // Copies in step one, so that the loops run over whole registers.
        let x = vector(x.cast_mut(), x_count, x_step);
        let mut x: Vec<f64> = (0..x_count).map(|index| x.get(index, 0)).collect();
        let parts = |count: usize, unit: usize, work: &(dyn Fn(Range<usize>) + Sync)| {
            if m.saturating_mul(n) < 2 * threads::cheap() {
                work(0..count);
            } else {
                in_pieces(count, threads::available(), unit, work);
            }
        };
        if turn {
            parts(n, SUMS, &|cols| {
                for first in cols.clone().step_by(SUMS) {
                    let count = SUMS.min(cols.end - first);
                    let sums = column_sums(m, count, a.from(0, first), &x);
                    for (offset, sum) in sums[..count].iter().enumerate() {
                        add_product(y.entry(first + offset, 0), alpha, *sum);
                    }
                }
            });
            return;
        }
        for value in &mut x {
            *value *= alpha;
        }
        if y_step == 1 {
            parts(m, 64, &|rows| {
                // The rows a pass goes over stay in the first-level cache.
                for top in rows.clone().step_by(1024) {
                    let height = 1024.min(rows.end - top);
                    let to = std::slice::from_raw_parts_mut(y.entry(top, 0), height);
                    add_columns(a.from(top, 0), &x, to);
                }
            });
        } else {
            for (col, &by) in x.iter().enumerate() {
                add_column(m, by, a.entry(0, col), 1, y.at, y.row);
            }
        }
    }
}

/// A Fortran vector as a matrix of one column.
fn vector(at: *mut f64, count: usize, step: isize) -> Grid {
    let first = if step < 0 {
        at.wrapping_offset((1 - count as isize) * step)
    } else {
        at
    };
    Grid {
        at: first,
        row: step,
        col: 0,
    }
}

#[contraction::contract]
#[inline(always)]
unsafe fn add_product(to: *mut f64, left: f64, right: f64) {
    // SAFETY: the caller's to write.
    unsafe { *to += left * right }
}

/// Columns whose sums are taken together.
const SUMS: usize = 8;

/// `sum(a[, col] * x)` for up to [`SUMS`] columns, each in the order of the rows.
unsafe fn column_sums(rows: usize, cols: usize, a: Grid, x: &[f64]) -> [f64; SUMS] {
    // SAFETY: the caller's.
    let columns: [&[f64]; SUMS] = std::array::from_fn(|col| unsafe {
        std::slice::from_raw_parts(a.entry(0, col.min(cols - 1)), rows)
    });
    sum_columns(&columns, &x[..rows])
}

#[contraction::contract]
fn sum_columns(columns: &[&[f64]; SUMS], x: &[f64]) -> [f64; SUMS] {
    let mut sums = [0.0; SUMS];
    let columns = columns.map(|column| &column[..x.len()]);
    for (row, &value) in x.iter().enumerate() {
        for (sum, column) in sums.iter_mut().zip(&columns) {
            *sum += column[row] * value;
        }
    }
    sums
}

/// `to += x[0] * a[, 0]`, then the next column, and so on.
#[contraction::contract]
unsafe fn add_columns(a: Grid, x: &[f64], to: &mut [f64]) {
    let count = to.len();
    let mut col = 0;
    while col + 4 <= x.len() {
        // SAFETY: the caller's.
        let [c0, c1, c2, c3]: [&[f64]; 4] = std::array::from_fn(|offset| unsafe {
            std::slice::from_raw_parts(a.entry(0, col + offset), count)
        });
        let (x0, x1, x2, x3) = (x[col], x[col + 1], x[col + 2], x[col + 3]);
        for (index, to) in to.iter_mut().enumerate() {
            let mut sum = *to;
            sum += c0[index] * x0;
            sum += c1[index] * x1;
            sum += c2[index] * x2;
            sum += c3[index] * x3;
            *to = sum;
        }
        col += 4;
    }
    for (col, &by) in x.iter().enumerate().skip(col) {
        // SAFETY: the caller's.
        unsafe { add_column(count, by, a.entry(0, col), 1, to.as_mut_ptr(), 1) };
    }
}

/// `dsymv`: `y = alpha * a * x + beta * y`, reading one triangle of the symmetric `a`.
///
/// # Safety
///
/// As for [`dgemv`].
#[allow(clippy::too_many_arguments)]
pub unsafe fn dsymv(
    triangle: Triangle,
    n: usize,
    alpha: f64,
    a: *const f64,
    lda: usize,
    x: *const f64,
    x_step: isize,
    beta: f64,
    y: *mut f64,
    y_step: isize,
) {
    if n == 0 || (alpha == 0.0 && beta == 1.0) {
        return;
    }
    let a = Grid::new(a, lda);
    // SAFETY: the caller's, throughout.
    unsafe {
        let y = vector(y, n, y_step);
        scale(n, 1, beta, Part::All, y);
        if alpha == 0.0 {
            return;
        }
        let x = vector(x.cast_mut(), n, x_step);
        let x: Vec<f64> = (0..n).map(|index| x.get(index, 0)).collect();
        let mut to: Vec<f64> = (0..n).map(|index| y.get(index, 0)).collect();
        // Four columns go together: first their entries inside the block on the diagonal, or
        // last where the triangle ends in it, in the reference's order.
        let mut first = 0;
        while first < n {
            let cols = first..n.min(first + 4);
            let by: [f64; 4] = std::array::from_fn(|offset| {
                x.get(first + offset).map_or(0.0, |value| alpha * value)
            });
            let mut sums = [0.0; 4];
            if triangle == Triangle::Upper {
                mirrored(
                    a.from(0, first),
                    &by,
                    cols.len(),
                    &x[..first],
                    &mut to[..first],
                    &mut sums,
                );
                for (offset, col) in cols.clone().enumerate() {
                    for row in first..col {
                        let entry = a.get(row, col);
                        add_product(&mut to[row], by[offset], entry);
                        add_product(&mut sums[offset], entry, x[row]);
                    }
                    add_product(&mut to[col], by[offset], a.get(col, col));
                    add_product(&mut to[col], alpha, sums[offset]);
                }
            } else {
                for (offset, col) in cols.clone().enumerate() {
                    add_product(&mut to[col], by[offset], a.get(col, col));
                    for row in col + 1..cols.end {
                        let entry = a.get(row, col);
                        add_product(&mut to[row], by[offset], entry);
                        add_product(&mut sums[offset], entry, x[row]);
                    }
                }
                let rest = cols.end;
                mirrored(
                    a.from(rest, first),
                    &by,
                    cols.len(),
                    &x[rest..],
                    &mut to[rest..],
                    &mut sums,
                );
                for (offset, col) in cols.clone().enumerate() {
                    add_product(&mut to[col], alpha, sums[offset]);
                }
            }
            first = cols.end;
        }
        for (index, value) in to.into_iter().enumerate() {
            y.set(index, 0, value);
        }
    }
}

/// For each of up to four columns in order: `to += by * a[, col]` and `sum += a[, col] * x`.
#[contraction::contract]
unsafe fn mirrored(
    a: Grid,
    by: &[f64; 4],
    cols: usize,
    x: &[f64],
    to: &mut [f64],
    sums: &mut [f64; 4],
) {
    let count = to.len();
    if count == 0 {
        return;
    }
    let x = &x[..count];
    // SAFETY: the caller's.
    let column = |col: usize| unsafe { std::slice::from_raw_parts(a.entry(0, col), count) };
    if cols == 4 {
        let [c0, c1, c2, c3] = [column(0), column(1), column(2), column(3)];
        let mut held = *sums;
        for index in 0..count {
            let mut sum = to[index];
            sum += c0[index] * by[0];
            sum += c1[index] * by[1];
            sum += c2[index] * by[2];
            sum += c3[index] * by[3];
            to[index] = sum;
            let value = x[index];
            held[0] += c0[index] * value;
            held[1] += c1[index] * value;
            held[2] += c2[index] * value;
            held[3] += c3[index] * value;
        }
        *sums = held;
        return;
    }
    for col in 0..cols {
        let column = column(col);
        for index in 0..count {
            to[index] += column[index] * by[col];
            sums[col] += column[index] * x[index];
        }
    }
}
