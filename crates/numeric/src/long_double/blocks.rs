//! Long double sums of many doubles, a block at a time, with the bits that adding one value
//! after the other gives. This is for machines without an x87 unit, such as Apple's: the
//! software model takes some 20 ns for each addition, and this 3 to 7 ns on one core. The
//! x87 unit adds as fast as two or three cores do this, so machines with one do not use it.
//!
//! Additions that round cannot change places, but their effect can be worked out before the
//! running total is known. While the total keeps its sign and its power of two, it is a whole
//! number of units, the unit being the last bit of its significand, and adding `x` adds `x`
//! rounded to a whole number of units. Only a tie, `x` halfway between two whole numbers,
//! depends on the total, and there on whether it is even, since ties round to even. So the
//! effect of a block is one whole number for an even total and one for an odd total. Where the
//! total leaves its power of two inside a block, the block's values are added one by one. On
//! several cores a plain double sum guesses the power of two each block starts with.

use {
    super::extended::{LongDouble, Repr},
    crate::threads,
};

const BLOCK: usize = 512;

/// What a block adds to a total of the given sign and exponent.
#[derive(Clone, Copy)]
struct Effect {
    negative: bool,
    /// The exponent of the total's last significand bit.
    exponent: i32,
    /// The units added to the significand when it is even and when it is odd.
    change: [i64; 2],
    /// Bounds of what is added at any point of the block.
    low: i64,
    high: i64,
}

impl Effect {
    /// This effect and then `next`, or `None` when the units may not fit.
    fn then(self, next: Effect) -> Option<Effect> {
        let [even, odd] = self.change;
        Some(Effect {
            change: [
                even.checked_add(next.change[(even & 1) as usize])?,
                odd.checked_add(next.change[(odd & 1 ^ 1) as usize])?,
            ],
            low: self.low.min(even.min(odd).checked_add(next.low)?),
            high: self.high.max(even.max(odd).checked_add(next.high)?),
            ..self
        })
    }

    /// The total after the block, or `None` when the block's assumption about it fails.
    fn apply(self, total: LongDouble) -> Option<LongDouble> {
        let Repr::Finite {
            negative,
            significand,
            exponent,
        } = total.0
        else {
            return None;
        };
        if negative != self.negative || exponent != self.exponent {
            return None;
        }
        let start = i128::from(significand);
        // At the lowest significand a smaller exact sum would have rounded to a finer unit.
        if start + i128::from(self.low) <= 1 << 63 || start + i128::from(self.high) >= 1 << 64 {
            return None;
        }
        let change = self.change[(significand & 1) as usize];
        Some(LongDouble(Repr::Finite {
            negative,
            significand: significand.wrapping_add_signed(change),
            exponent,
        }))
    }
}

/// The nearest whole number, ties to even, for a magnitude below 2^61. Others give any number.
#[inline(always)]
fn nearest(value: f64) -> i64 {
    // `round_ties_even` is a library call on baseline x86-64, which converts with that rounding.
    #[cfg(target_arch = "x86_64")]
    // SAFETY: SSE2 is part of the architecture.
    unsafe {
        use std::arch::x86_64::{_mm_cvtsd_si64, _mm_set_sd};
        _mm_cvtsd_si64(_mm_set_sd(value))
    }
    #[cfg(not(target_arch = "x86_64"))]
    {
        value.round_ties_even() as i64
    }
}

/// How many additions pass between two looks at a lane's bounds.
const GROUP: usize = 2;

/// The effect of `values` on a total near `guess`, NaNs left out with `SKIP_NAN`. `None` when no
/// total near it could take them without changing its power of two. No value's magnitude is
/// over `largest`.
fn effect<const SKIP_NAN: bool>(values: &[f64], guess: f64, largest: f64) -> Option<Effect> {
    let power = (guess.to_bits() >> 52 & 0x7ff) as i32 - 1023;
    if !(-800..=900).contains(&power) {
        return None;
    }
    let exponent = power - 63;
    let scale = f64::from_bits(((1023 - exponent) as u64) << 52);
    // Whole units then fit a double and a group's sum 64 bits.
    if largest * scale >= (1u64 << 60) as f64 {
        return None;
    }
    // How far a sum gets from the ones that a lane looks at.
    let slack = GROUP as i64 * (nearest(largest * scale) + 2);
    let scale = scale.copysign(guess);
    // The halves take turns, which keeps the processor busy while one waits for its last sum.
    let half = values.len() / (2 * GROUP) * GROUP;
    let (first, second) = values.split_at(half);
    let (mut left, mut right) = (Lane::default(), Lane::default());
    let (first, _) = first.as_chunks::<GROUP>();
    let (second, rest) = second.as_chunks::<GROUP>();
    for (x, y) in first.iter().zip(second) {
        if left.tied && right.tied {
            for (&x, &y) in x.iter().zip(y) {
                left.add::<SKIP_NAN, true>(x, scale);
                right.add::<SKIP_NAN, true>(y, scale);
            }
        } else {
            for (&x, &y) in x.iter().zip(y) {
                left.add::<SKIP_NAN, false>(x, scale);
                right.add::<SKIP_NAN, false>(y, scale);
            }
        }
        left.look();
        right.look();
    }
    for &y in second[first.len()..].as_flattened().iter().chain(rest) {
        right.add::<SKIP_NAN, false>(y, scale);
        right.look();
    }
    let [left, right] = [left, right].map(|lane| lane.effect(guess < 0.0, exponent, slack));
    left?.then(right?)
}

/// The running effect on an even total.
#[derive(Default)]
struct Lane {
    sum: i64,
    low: i64,
    high: i64,
    /// Whether a tie came up, and what more an odd total then adds. After a tie the total is
    /// even either way.
    tied: bool,
    odd: i64,
}

impl Lane {
    /// Adds `value` in units. `TIED` says that `tied` is set already.
    #[inline(always)]
    fn add<const SKIP_NAN: bool, const TIED: bool>(&mut self, value: f64, scale: f64) {
        // The scale is a power of two, so this is exact unless it underflows, far below a tie.
        let units = read::<SKIP_NAN>(value) * scale;
        let whole = nearest(units);
        let rest = (units - whole as f64).to_bits();
        // All ones at a tie. The compiler would make a comparison a branch, and ties are random.
        let apart = (rest << 1) ^ (0.5f64.to_bits() << 1);
        let tie = !((apart | apart.wrapping_neg()) as i64 >> 63);
        // `whole` is the even neighbour, which an odd sum must not take. This is the way to the
        // other one, 1 or -1.
        let other = rest as i64 >> 63 | 1;
        if !TIED && tie != 0 && !self.tied {
            self.tied = true;
            self.odd = if self.sum & 1 == 0 { other } else { -other };
        }
        let chosen = other & tie & -(self.sum & 1);
        self.sum = self.sum.wrapping_add(whole + chosen);
    }

    #[inline(always)]
    fn look(&mut self) {
        self.low = self.low.min(self.sum);
        self.high = self.high.max(self.sum);
    }

    fn effect(self, negative: bool, exponent: i32, slack: i64) -> Option<Effect> {
        // A group adds less than 2^61, so a sum that leaves these bounds is seen out there.
        let limit = 1i64 << 62;
        if self.low <= -limit || self.high >= limit {
            return None;
        }
        Some(Effect {
            negative,
            exponent,
            change: [self.sum, self.sum + self.odd],
            low: self.low - slack,
            high: self.high + slack,
        })
    }
}

#[inline(always)]
fn read<const SKIP_NAN: bool>(value: f64) -> f64 {
    if SKIP_NAN && value.is_nan() {
        0.0
    } else {
        value
    }
}

/// The double sum of `values`, in no particular order, and their largest magnitude.
fn rough_sum<const SKIP_NAN: bool>(values: &[f64]) -> (f64, f64) {
    let mut sums = [0.0; 8];
    let mut largest = [0.0f64; 8];
    let (chunks, rest) = values.as_chunks::<8>();
    for chunk in chunks {
        for lane in 0..8 {
            let value = read::<SKIP_NAN>(chunk[lane]);
            sums[lane] += value;
            let size = value.abs();
            largest[lane] = if size > largest[lane] {
                size
            } else {
                largest[lane]
            };
        }
    }
    let mut sum = sums.iter().sum::<f64>();
    let mut most = largest.iter().fold(0.0, |most: f64, &size| most.max(size));
    for &value in rest {
        let value = read::<SKIP_NAN>(value);
        sum += value;
        most = most.max(value.abs());
    }
    (sum, most)
}

/// `total` plus every value in order on this thread, or every value but NaNs with `SKIP_NAN`.
pub(super) fn add_in_blocks<const SKIP_NAN: bool>(total: LongDouble, values: &[f64]) -> LongDouble {
    values.chunks(BLOCK).fold(total, |total, values| {
        add_block::<SKIP_NAN>(total, values).unwrap_or_else(|| {
            // A total that wanders past a power of two does so in few of the shorter pieces.
            values.chunks(BLOCK / 8).fold(total, |total, values| {
                add_block::<SKIP_NAN>(total, values)
                    .unwrap_or_else(|| super::add_each::<SKIP_NAN>(total, values))
            })
        })
    })
}

fn add_block<const SKIP_NAN: bool>(total: LongDouble, values: &[f64]) -> Option<LongDouble> {
    let (sum, largest) = rough_sum::<SKIP_NAN>(values);
    if !sum.is_finite() {
        return None;
    }
    effect::<SKIP_NAN>(values, total.to_f64(), largest)?.apply(total)
}

/// `total` plus every value in order, as [`super::add_all`] gives it, or
/// [`super::add_all_numbers`] with `skip_nan`. `None` when one core does as well, or when a value
/// may not be finite, whose sum another loop must work out.
pub fn add_all_on_threads(total: LongDouble, values: &[f64], skip_nan: bool) -> Option<LongDouble> {
    if super::HAS_X87 || values.len() < threads::costly() || threads::available() == 1 {
        return None;
    }
    if skip_nan {
        add_blocks::<true>(total, values)
    } else {
        add_blocks::<false>(total, values)
    }
}

fn add_blocks<const SKIP_NAN: bool>(mut total: LongDouble, values: &[f64]) -> Option<LongDouble> {
    let block = |index: usize| &values[index * BLOCK..values.len().min((index + 1) * BLOCK)];
    let mut guesses = vec![(0.0, 0.0); values.len().div_ceil(BLOCK)];
    threads::split(&mut guesses, 1, |start, sums| {
        for (index, sum) in (start..).zip(sums) {
            *sum = rough_sum::<SKIP_NAN>(block(index));
        }
        false
    });
    let mut guess = total.to_f64();
    for (sum, _) in &mut guesses {
        guess += std::mem::replace(sum, guess);
    }
    if !guess.is_finite() {
        return None;
    }
    let mut effects: Vec<Option<Effect>> = vec![None; guesses.len()];
    threads::split(&mut effects, 1, |start, effects| {
        for (index, slot) in (start..).zip(effects) {
            let (guess, largest) = guesses[index];
            *slot = effect::<SKIP_NAN>(block(index), guess, largest);
        }
        false
    });
    for (index, effect) in effects.into_iter().enumerate() {
        total = match effect.and_then(|effect| effect.apply(total)) {
            Some(total) => total,
            None => add_in_blocks::<SKIP_NAN>(total, block(index)),
        };
    }
    Some(total)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Values of many shapes: every one must sum as the one-by-one loop does.
    #[test]
    fn block_sums_match_the_loop() {
        let mut state = 88_172_645_463_325_252u64;
        let mut next = move || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        };
        let mut applied = 0;
        for round in 0..400u64 {
            let count = 1 + (next() % 40_000) as usize;
            let spread = [0, 1, 4, 11, 40, 64, 200, 900][(round % 8) as usize];
            let bits = [52, 30, 3, 0][(round / 8 % 4) as usize];
            let sign = round / 32 % 3;
            let values: Vec<f64> = (0..count)
                .map(|_| {
                    let fraction = next() >> 12 >> (52 - bits) << (52 - bits);
                    let power = 1023 - (next() % (spread + 1)) + spread / 2;
                    let negative = match sign {
                        0 => 0,
                        1 => 1,
                        _ => next() & 1,
                    };
                    f64::from_bits(negative << 63 | power << 52 | fraction)
                })
                .collect();
            let start = match round % 3 {
                0 => LongDouble::ZERO,
                1 => LongDouble::from(1e6) / 3,
                _ => LongDouble::from(-0.1),
            };
            let expected = super::super::add_all(start, &values);
            let Some(found) = add_blocks::<false>(start, &values) else {
                panic!("finite values declined");
            };
            assert_eq!(format!("{found:?}"), format!("{expected:?}"), "{round}");
            let found = add_in_blocks::<false>(start, &values);
            assert_eq!(format!("{found:?}"), format!("{expected:?}"), "{round}");
            // One block at a time, from a guess that is right, which must often apply.
            let mut total = start;
            for block in values.chunks(300) {
                let after = super::super::add_all(total, block);
                if let Some(found) =
                    effect::<false>(block, total.to_f64(), rough_sum::<false>(block).1)
                        .and_then(|effect| effect.apply(total))
                {
                    assert_eq!(format!("{found:?}"), format!("{after:?}"), "{round}");
                    applied += 1;
                }
                total = after;
            }
            let mut holes = values;
            for index in (0..count).step_by(7) {
                holes[index] = f64::NAN;
            }
            let expected = super::super::add_all_numbers(start, &holes);
            let found = add_blocks::<true>(start, &holes);
            assert_eq!(format!("{found:?}"), format!("{:?}", Some(expected)));
            let found = add_in_blocks::<true>(start, &holes);
            assert_eq!(format!("{found:?}"), format!("{expected:?}"));
            assert!(add_blocks::<false>(start, &holes).is_none());
            holes[count / 2] = [f64::INFINITY, f64::NEG_INFINITY, f64::MAX][(round % 3) as usize];
            for index in (0..count).step_by(7) {
                holes[index] = 1e308;
            }
            let expected = super::super::add_all(start, &holes);
            let found = add_in_blocks::<false>(start, &holes);
            assert_eq!(format!("{found:?}"), format!("{expected:?}"));
        }
        assert!(applied > 1000, "{applied}");
    }
}
