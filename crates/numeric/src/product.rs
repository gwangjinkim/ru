//! Large real matrix products in cache-sized blocks.
//!
//! Every entry of the result adds its terms in ascending order, each product rounded before it
//! is added, as reference BLAS does. The blocks only change which entries are worked on
//! together, so the bits are those of the plain loops.

use {crate::threads, std::sync::Mutex};

/// Rows and columns of the result computed at once: 12 sums fill the registers of AVX2.
pub(crate) const ROWS: usize = 12;
pub(crate) const COLS: usize = 4;
/// Terms per pass, so that a packed panel stays in the first-level cache.
const TERMS: usize = 256;
/// Rows of packed panels per pass, for the second-level cache.
const BLOCK: usize = 8 * ROWS;

/// A matrix read as the left operand's `(row, term)` or the right operand's `(col, term)`:
/// entry `(entry, term)` is at `entry * entry_step + term * term_step`.
#[derive(Clone, Copy)]
pub struct Operand<'a> {
    pub values: &'a [f64],
    pub entry_step: usize,
    pub term_step: usize,
}

/// Writes the `rows` by `z.len() / rows` product of `terms` terms per entry into `z`. With
/// `upper`, entries below the diagonal are unspecified. So is which NaN a NaN entry holds.
pub fn multiply(
    rows: usize,
    terms: usize,
    left: Operand<'_>,
    right: Operand<'_>,
    upper: bool,
    z: &mut [f64],
) {
    if rows == 0 || z.is_empty() {
        return;
    }
    let cols = z.len() / rows;
    let threads = if rows * terms * cols < 10 * threads::cheap() {
        1
    } else {
        threads::available()
    };
    // The columns of an upper triangle differ in work, so there it takes more pieces.
    let pieces = if upper { 4 * threads } else { threads };
    let width = cols.div_ceil(pieces).next_multiple_of(COLS);
    let pieces: Vec<_> = z
        .chunks_mut(width * rows)
        .enumerate()
        .map(|(index, piece)| Mutex::new((index * width, piece)))
        .collect();
    threads::for_each(pieces.len(), |index| {
        if let Ok(mut piece) = pieces[index].lock() {
            let first = piece.0;
            columns(rows, terms, left, right, upper, first, piece.1);
        }
    });
}

/// The columns of the result from `first` on, as many as `z` holds.
fn columns(
    rows: usize,
    terms: usize,
    left: Operand<'_>,
    right: Operand<'_>,
    upper: bool,
    first: usize,
    z: &mut [f64],
) {
    z.fill(0.0);
    let cols = z.len() / rows;
    let rows_needed = if upper { rows.min(first + cols) } else { rows };
    let mut panels = vec![[0.0; ROWS]; TERMS * BLOCK / ROWS];
    let mut scales = [[0.0; COLS]; TERMS];
    for term in (0..terms).step_by(TERMS) {
        let length = TERMS.min(terms - term);
        for top in (0..rows_needed).step_by(BLOCK) {
            let bottom = rows_needed.min(top + BLOCK);
            for (panel, start) in panels
                .chunks_exact_mut(TERMS)
                .zip((top..bottom).step_by(ROWS))
            {
                let height = ROWS.min(bottom - start);
                for (offset, line) in panel[..length].iter_mut().enumerate() {
                    let base = (term + offset) * left.term_step;
                    for (row, value) in line[..height].iter_mut().enumerate() {
                        *value = left.values[base + (start + row) * left.entry_step];
                    }
                    line[height..].fill(0.0);
                }
            }
            for col in (0..cols).step_by(COLS) {
                let count = COLS.min(cols - col);
                for (offset, line) in scales[..length].iter_mut().enumerate() {
                    let base = (term + offset) * right.term_step;
                    for (place, value) in line[..count].iter_mut().enumerate() {
                        *value = right.values[base + (first + col + place) * right.entry_step];
                    }
                    line[count..].fill(0.0);
                }
                for (panel, start) in panels.chunks_exact(TERMS).zip((top..bottom).step_by(ROWS)) {
                    if upper && start >= first + col + count {
                        break;
                    }
                    let height = ROWS.min(bottom - start);
                    let mut sums = [[0.0; ROWS]; COLS];
                    for (place, sums) in sums[..count].iter_mut().enumerate() {
                        let at = (col + place) * rows + start;
                        sums[..height].copy_from_slice(&z[at..at + height]);
                    }
                    add_terms(&panel[..length], &scales[..length], &mut sums);
                    for (place, sums) in sums[..count].iter().enumerate() {
                        let at = (col + place) * rows + start;
                        z[at..at + height].copy_from_slice(&sums[..height]);
                    }
                }
            }
        }
    }
}

pub(crate) fn add_terms(
    panel: &[[f64; ROWS]],
    scales: &[[f64; COLS]],
    sums: &mut [[f64; ROWS]; COLS],
) {
    #[cfg(all(target_arch = "x86_64", not(fused_products)))]
    if std::arch::is_x86_feature_detected!("avx2") {
        // SAFETY: the processor has AVX2.
        return unsafe { add_terms_avx2(panel, scales, sums) };
    }
    add_terms_plainly(panel, scales, sums);
}

/// [`add_terms_plainly`] on wider registers. Rust never fuses a product with its addition, so
/// the bits stay the same.
#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "avx2")]
fn add_terms_avx2(panel: &[[f64; ROWS]], scales: &[[f64; COLS]], sums: &mut [[f64; ROWS]; COLS]) {
    add_terms_plainly(panel, scales, sums);
}

#[contraction::contract]
#[inline(always)]
fn add_terms_plainly(
    panel: &[[f64; ROWS]],
    scales: &[[f64; COLS]],
    sums: &mut [[f64; ROWS]; COLS],
) {
    let mut held = *sums;
    for (values, scales) in panel.iter().zip(scales) {
        for (sums, &scale) in held.iter_mut().zip(scales) {
            for (sum, &value) in sums.iter_mut().zip(values) {
                *sum += value * scale;
            }
        }
    }
    *sums = held;
}
