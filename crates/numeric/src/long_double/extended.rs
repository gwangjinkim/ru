//! A software model of the x87 80-bit `long double`, one operation at a time.

use std::{
    cmp::Ordering,
    ops::{Add, AddAssign, Div, Mul, Sub},
};

/// A value with a 64-bit significand and an unbounded exponent, rounded to nearest even after
/// every operation the way x87 extended precision is. Infinities and NaN keep their double.
#[derive(Clone, Copy, Debug)]
pub struct LongDouble(pub(super) Repr);

#[derive(Clone, Copy, Debug)]
pub(super) enum Repr {
    /// `significand * 2^exponent`, with the top bit of a nonzero significand set.
    Finite {
        negative: bool,
        significand: u64,
        exponent: i32,
    },
    Special(f64),
}

/// Guard bits kept below an aligned significand, enough for a correctly rounded sum.
const GUARD: u32 = 62;

/// `ln 2` to 64 bits, `LN_2 * 2^-64`, and what it leaves out.
const LN_2: u64 = 0xb172_17f7_d1cf_79ac;
const LN_2_REST: f64 = -1.145_835_272_679_873_3e-20;

/// The exponential and logarithms, which C's `expl`, `logl` and `log1pl` round to within about a
/// unit of the 64th bit. So do these, which leaves the double they are rounded to the same.
impl LongDouble {
    /// A double that acts as this value does in an operation with an infinity, a NaN or a zero
    /// divisor. The value itself may be past a double's range, where it would act as another
    /// infinity or zero.
    fn stand_in(self) -> f64 {
        match self.0 {
            Repr::Special(value) => value,
            Repr::Finite {
                negative,
                significand,
                ..
            } => {
                let size = if significand == 0 { 0.0 } else { 1.0 };
                if negative { -size } else { size }
            }
        }
    }

    fn times_two_to(self, power: i32) -> LongDouble {
        match self.0 {
            Repr::Finite {
                negative,
                significand,
                exponent,
            } if significand != 0 => LongDouble(Repr::Finite {
                negative,
                significand,
                exponent: exponent + power,
            }),
            _ => self,
        }
    }

    pub fn exp(self) -> LongDouble {
        let value = self.to_f64();
        if value.is_nan() || value == f64::INFINITY {
            return self;
        }
        // The range of `long double`: C's `expl` underflows and overflows past it.
        if value < -11_400.0 {
            return LongDouble::ZERO;
        }
        if value > 11_357.0 {
            return LongDouble::from(f64::INFINITY);
        }
        let turns = (value / std::f64::consts::LN_2).round();
        let ln_2 = LongDouble(Repr::Finite {
            negative: false,
            significand: LN_2,
            exponent: -64,
        });
        let turns_exact = LongDouble::from(turns);
        let rest = self - turns_exact * ln_2 - LongDouble::from(turns * LN_2_REST);
        // The terms of the series fall below 2^-70 for |r| < 0.35.
        let one = LongDouble::from(1.0);
        let mut sum = one;
        for index in (1..=20).rev() {
            sum = one + rest * sum / LongDouble::from(f64::from(index));
        }
        sum.times_two_to(turns as i32)
    }

    pub fn ln(self) -> LongDouble {
        let value = self.to_f64();
        if value.is_nan() || value < 0.0 {
            return LongDouble::from(f64::NAN);
        }
        let Repr::Finite {
            significand,
            exponent,
            ..
        } = self.0
        else {
            return self;
        };
        if significand == 0 {
            return LongDouble::from(f64::NEG_INFINITY);
        }
        // `2 atanh((m - 1) / (m + 1))` keeps every digit for a significand near one, where the
        // logarithm itself is small. The significand is taken from [0.7, 1.42) for that.
        let mut power = exponent + 63;
        if self.times_two_to(-power).to_f64() > std::f64::consts::SQRT_2 {
            power += 1;
        }
        let scaled = self.times_two_to(-power);
        let one = LongDouble::from(1.0);
        let ratio = (scaled - one) / (scaled + one);
        let square = ratio * ratio;
        let mut sum = LongDouble::ZERO;
        for index in (0..=14).rev() {
            sum = one / LongDouble::from(f64::from(2 * index + 1)) + square * sum;
        }
        let small = ratio * sum * LongDouble::from(2.0);
        let ln_2 = LongDouble(Repr::Finite {
            negative: false,
            significand: LN_2,
            exponent: -64,
        });
        let turns = f64::from(power);
        LongDouble::from(turns) * ln_2 + (LongDouble::from(turns * LN_2_REST) + small)
    }

    /// `ln(1 - self)`, C's `log1pl(-x)`.
    pub fn ln_of_complement(self) -> LongDouble {
        let one = LongDouble::from(1.0);
        if self.to_f64().abs() > 1e-3 {
            return (one - self).ln();
        }
        let mut sum = LongDouble::ZERO;
        for index in (1..=9).rev() {
            sum = one / LongDouble::from(f64::from(index)) + self * sum;
        }
        LongDouble::ZERO - self * sum
    }
}

impl LongDouble {
    pub const ZERO: LongDouble = LongDouble(Repr::Finite {
        negative: false,
        significand: 0,
        exponent: 0,
    });

    pub fn to_f64(self) -> f64 {
        match self.0 {
            Repr::Special(value) => value,
            Repr::Finite {
                negative,
                significand,
                exponent,
            } => {
                let magnitude = if significand == 0 {
                    0.0
                } else {
                    significand_to_f64(significand, exponent)
                };
                if negative { -magnitude } else { magnitude }
            }
        }
    }

    pub fn is_finite(self) -> bool {
        self.to_f64().is_finite()
    }

    /// The correctly rounded square root, as `sqrtl` gives it.
    pub fn sqrt(self) -> LongDouble {
        let Repr::Finite {
            negative,
            significand,
            exponent,
        } = self.0
        else {
            return LongDouble(Repr::Special(self.to_f64().sqrt()));
        };
        if significand == 0 {
            return self;
        }
        if negative {
            return LongDouble(Repr::Special(f64::NAN));
        }
        // Widen to 127 or 128 bits with an even exponent left over, so the integer root has
        // exactly 64 bits.
        let shift = if (exponent - 63) % 2 == 0 { 63 } else { 64 };
        let radicand = (significand as u128) << shift;
        let mut root = (radicand as f64).sqrt() as u128 + (1 << 13);
        loop {
            let next = (root + radicand / root) / 2;
            if next >= root {
                break;
            }
            root = next;
        }
        // An integer radicand is never exactly halfway between two roots, so rounding to
        // nearest only asks whether it passes `root^2 + root`.
        let rounded = if radicand - root * root > root {
            root + 1
        } else {
            root
        };
        round_wide(false, rounded, (exponent - shift) / 2)
    }

    /// The largest integer not above the value, as `floorl` gives it.
    pub fn floor(self) -> LongDouble {
        let Repr::Finite {
            negative,
            significand,
            exponent,
        } = self.0
        else {
            return self;
        };
        if significand == 0 || exponent >= 0 {
            return self;
        }
        let fraction_bits = exponent.unsigned_abs();
        let (whole, has_fraction) = if fraction_bits >= 64 {
            (0, true)
        } else {
            (
                significand >> fraction_bits,
                significand & ((1u64 << fraction_bits) - 1) != 0,
            )
        };
        let whole = if negative && has_fraction {
            whole as u128 + 1
        } else {
            whole as u128
        };
        if whole == 0 {
            return LongDouble(Repr::Finite {
                negative,
                significand: 0,
                exponent: 0,
            });
        }
        round_wide(negative, whole, 0)
    }

    /// The nearest integer, ties to even, as `nearbyintl` gives it in the default rounding mode.
    pub fn nearbyint(self) -> LongDouble {
        let Repr::Finite {
            negative,
            significand,
            exponent,
        } = self.0
        else {
            return self;
        };
        if significand == 0 || exponent >= 0 {
            return self;
        }
        let fraction_bits = exponent.unsigned_abs();
        if fraction_bits > 64 {
            // Below one half.
            return LongDouble(Repr::Finite {
                negative,
                significand: 0,
                exponent: 0,
            });
        }
        let wide = significand as u128;
        let whole = wide >> fraction_bits;
        let rest = wide & ((1u128 << fraction_bits) - 1);
        let half = 1u128 << (fraction_bits - 1);
        let rounded = if rest > half || (rest == half && whole & 1 == 1) {
            whole + 1
        } else {
            whole
        };
        if rounded == 0 {
            return LongDouble(Repr::Finite {
                negative,
                significand: 0,
                exponent: 0,
            });
        }
        round_wide(negative, rounded, 0)
    }

    /// A positive value from a significand with its top bit set and the power of two that
    /// scales it, the layout of the x87 format's bytes.
    pub const fn from_parts(significand: u64, exponent: i32) -> LongDouble {
        LongDouble(Repr::Finite {
            negative: false,
            significand,
            exponent,
        })
    }

    /// `self + a * b`, rounded after each.
    #[inline(always)]
    pub fn plus_product(self, a: LongDouble, b: LongDouble) -> LongDouble {
        self + a * b
    }

    fn negate(self) -> LongDouble {
        match self.0 {
            Repr::Special(value) => LongDouble(Repr::Special(-value)),
            Repr::Finite {
                negative,
                significand,
                exponent,
            } => LongDouble(Repr::Finite {
                negative: !negative,
                significand,
                exponent,
            }),
        }
    }
}

impl PartialEq for LongDouble {
    fn eq(&self, other: &LongDouble) -> bool {
        self.partial_cmp(other) == Some(Ordering::Equal)
    }
}

impl PartialOrd for LongDouble {
    fn partial_cmp(&self, other: &LongDouble) -> Option<Ordering> {
        let (
            Repr::Finite {
                negative: left_negative,
                significand: left,
                exponent: left_exponent,
            },
            Repr::Finite {
                negative: right_negative,
                significand: right,
                exponent: right_exponent,
            },
        ) = (self.0, other.0)
        else {
            return self.to_f64().partial_cmp(&other.to_f64());
        };
        let sign = |negative: bool, significand: u64| match (significand, negative) {
            (0, _) => 0,
            (_, true) => -1,
            (_, false) => 1,
        };
        let (left_sign, right_sign) = (sign(left_negative, left), sign(right_negative, right));
        if left_sign != right_sign || left_sign == 0 {
            return Some(left_sign.cmp(&right_sign));
        }
        // Normalized significands make the exponent the leading key.
        let magnitude = (left_exponent, left).cmp(&(right_exponent, right));
        Some(if left_sign < 0 {
            magnitude.reverse()
        } else {
            magnitude
        })
    }
}

impl From<f64> for LongDouble {
    fn from(value: f64) -> LongDouble {
        if !value.is_finite() {
            return LongDouble(Repr::Special(value));
        }
        let negative = value.is_sign_negative();
        if value == 0.0 {
            return LongDouble(Repr::Finite {
                negative,
                significand: 0,
                exponent: 0,
            });
        }
        let bits = value.to_bits();
        let biased = ((bits >> 52) & 0x7ff) as i32;
        let fraction = bits & ((1 << 52) - 1);
        let (raw, exponent) = if biased == 0 {
            (fraction, -1074)
        } else {
            (fraction | (1 << 52), biased - 1075)
        };
        let shift = raw.leading_zeros();
        LongDouble(Repr::Finite {
            negative,
            significand: raw << shift,
            exponent: exponent - shift as i32,
        })
    }
}

impl Add for LongDouble {
    type Output = LongDouble;

    fn add(self, other: LongDouble) -> LongDouble {
        let (
            Repr::Finite {
                negative: left_negative,
                significand: left,
                exponent: left_exponent,
            },
            Repr::Finite {
                negative: right_negative,
                significand: right,
                exponent: right_exponent,
            },
        ) = (self.0, other.0)
        else {
            return LongDouble(Repr::Special(self.stand_in() + other.stand_in()));
        };
        if right == 0 {
            if left == 0 {
                // Only `-0 + -0` is negative zero under round to nearest.
                return LongDouble(Repr::Finite {
                    negative: left_negative && right_negative,
                    significand: 0,
                    exponent: 0,
                });
            }
            return self;
        }
        if left == 0 {
            return other;
        }
        let ((big_negative, big, big_exponent), (small_negative, small, small_exponent)) =
            if (left_exponent, left) >= (right_exponent, right) {
                (
                    (left_negative, left, left_exponent),
                    (right_negative, right, right_exponent),
                )
            } else {
                (
                    (right_negative, right, right_exponent),
                    (left_negative, left, left_exponent),
                )
            };
        let big_wide = (big as u128) << GUARD;
        let small_wide = (small as u128) << GUARD;
        let distance = (big_exponent - small_exponent) as u32;
        // Bits shifted out of the smaller operand survive as a sticky low bit, which is all the
        // rounding step needs to know about them.
        let small_aligned = if distance >= 127 {
            1
        } else {
            let shifted = small_wide >> distance;
            let lost = small_wide & ((1u128 << distance) - 1);
            shifted | u128::from(lost != 0)
        };
        let total = if big_negative == small_negative {
            big_wide + small_aligned
        } else {
            big_wide - small_aligned
        };
        if total == 0 {
            return LongDouble::ZERO;
        }
        round_wide(big_negative, total, big_exponent - GUARD as i32)
    }
}

impl Sub for LongDouble {
    type Output = LongDouble;

    // Subtraction is exactly addition of the negated operand, which flips only the sign.
    #[allow(clippy::suspicious_arithmetic_impl)]
    fn sub(self, other: LongDouble) -> LongDouble {
        self + other.negate()
    }
}

impl Mul for LongDouble {
    type Output = LongDouble;

    fn mul(self, other: LongDouble) -> LongDouble {
        let (
            Repr::Finite {
                negative: left_negative,
                significand: left,
                exponent: left_exponent,
            },
            Repr::Finite {
                negative: right_negative,
                significand: right,
                exponent: right_exponent,
            },
        ) = (self.0, other.0)
        else {
            return LongDouble(Repr::Special(self.stand_in() * other.stand_in()));
        };
        let negative = left_negative != right_negative;
        if left == 0 || right == 0 {
            return LongDouble(Repr::Finite {
                negative,
                significand: 0,
                exponent: 0,
            });
        }
        round_wide(
            negative,
            left as u128 * right as u128,
            left_exponent + right_exponent,
        )
    }
}

impl AddAssign<f64> for LongDouble {
    fn add_assign(&mut self, value: f64) {
        *self = *self + LongDouble::from(value);
    }
}

impl Div for LongDouble {
    type Output = LongDouble;

    fn div(self, other: LongDouble) -> LongDouble {
        let (
            Repr::Finite {
                negative: left_negative,
                significand: left,
                exponent: left_exponent,
            },
            Repr::Finite {
                negative: right_negative,
                significand: right,
                exponent: right_exponent,
            },
        ) = (self.0, other.0)
        else {
            return LongDouble(Repr::Special(self.stand_in() / other.stand_in()));
        };
        if right == 0 {
            return LongDouble(Repr::Special(self.stand_in() / other.stand_in()));
        }
        let negative = left_negative != right_negative;
        if left == 0 {
            return LongDouble(Repr::Finite {
                negative,
                significand: 0,
                exponent: 0,
            });
        }
        // Both significands have their top bit set, so the first quotient has at least 64
        // bits; two more bits and a sticky bit make the rounding exact.
        let numerator = (left as u128) << 64;
        let divisor = right as u128;
        let (quotient, remainder) = (numerator / divisor, numerator % divisor);
        let extra = (remainder << 2) / divisor;
        let sticky = u128::from((remainder << 2) % divisor != 0);
        round_wide(
            negative,
            (quotient << 2) | extra | sticky,
            left_exponent - right_exponent - 66,
        )
    }
}

/// Division by a count, which is how every GNU R mean finishes.
impl Div<usize> for LongDouble {
    type Output = LongDouble;

    fn div(self, count: usize) -> LongDouble {
        let Repr::Finite {
            negative,
            significand,
            exponent,
        } = self.0
        else {
            return LongDouble(Repr::Special(self.to_f64() / count as f64));
        };
        if count == 0 {
            return LongDouble(Repr::Special(self.to_f64() / 0.0));
        }
        if significand == 0 {
            return self;
        }
        let numerator = (significand as u128) << 64;
        let divisor = count as u128;
        let quotient = numerator / divisor;
        let sticky = u128::from(!numerator.is_multiple_of(divisor));
        round_wide(negative, quotient | sticky, exponent - 64)
    }
}

impl LongDouble {
    /// The value when it is finite before any rounding to double, so that a finite total too
    /// large for a double still counts, as it does in x87 registers. A sum of doubles never
    /// overflows the extended exponent range, so a total is finite exactly when every term
    /// is, which lets a caller test once after a kernel instead of once per term.
    pub fn finite(self) -> Option<LongDouble> {
        matches!(self.0, Repr::Finite { .. }).then_some(self)
    }

    /// From an integer, exactly when it fits 64 significand bits, as an x87 `fild` loads it.
    pub fn from_i64(value: i64) -> LongDouble {
        let LongDouble(magnitude) = LongDouble::from_u64(value.unsigned_abs());
        match magnitude {
            Repr::Finite {
                significand,
                exponent,
                ..
            } => LongDouble(Repr::Finite {
                negative: value < 0 && significand != 0,
                significand,
                exponent,
            }),
            special => LongDouble(special),
        }
    }

    /// From an unsigned integer, exactly.
    pub fn from_u64(value: u64) -> LongDouble {
        if value == 0 {
            return LongDouble::ZERO;
        }
        let shift = value.leading_zeros();
        LongDouble(Repr::Finite {
            negative: false,
            significand: value << shift,
            exponent: -(shift as i32),
        })
    }
}

/// The x87 extended format's bytes: the 64-bit significand with its explicit integer bit, then
/// the sign and a 15-bit exponent biased by 16383. `None` when the exponent leaves its range,
/// which only products and quotients of extreme values reach.
#[cfg(x87)]
pub(super) fn to_x87(value: LongDouble) -> Option<[u8; 10]> {
    let (negative, significand, biased) = match value.0 {
        Repr::Special(special) => {
            let bits = special.to_bits();
            let negative = bits >> 63 == 1;
            // An infinity has only the integer bit; a NaN keeps its payload below it.
            let payload = (bits & ((1 << 52) - 1)) << 11;
            (negative, (1 << 63) | payload, 0x7fff)
        }
        Repr::Finite {
            negative,
            significand: 0,
            ..
        } => (negative, 0, 0),
        Repr::Finite {
            negative,
            significand,
            exponent,
        } => {
            let biased = exponent + 63 + 16383;
            if !(1..0x7fff).contains(&biased) {
                return None;
            }
            (negative, significand, biased as u16)
        }
    };
    let mut bytes = [0u8; 10];
    bytes[..8].copy_from_slice(&significand.to_le_bytes());
    let top = biased | if negative { 0x8000 } else { 0 };
    bytes[8..].copy_from_slice(&top.to_le_bytes());
    Some(bytes)
}

#[cfg(x87)]
pub(super) fn from_x87(bytes: [u8; 10]) -> LongDouble {
    let mut low = [0u8; 8];
    low.copy_from_slice(&bytes[..8]);
    let significand = u64::from_le_bytes(low);
    let top = u16::from_le_bytes([bytes[8], bytes[9]]);
    let negative = top & 0x8000 != 0;
    let biased = i32::from(top & 0x7fff);
    if biased == 0x7fff {
        let fraction = (significand << 1) >> 12;
        let magnitude = if fraction == 0 {
            f64::INFINITY
        } else {
            f64::from_bits((0x7ff << 52) | fraction | (1 << 51))
        };
        return LongDouble(Repr::Special(if negative { -magnitude } else { magnitude }));
    }
    if significand == 0 {
        return LongDouble(Repr::Finite {
            negative,
            significand: 0,
            exponent: 0,
        });
    }
    // A denormal's exponent field is 0 but means the same scale as 1.
    let shift = significand.leading_zeros();
    LongDouble(Repr::Finite {
        negative,
        significand: significand << shift,
        exponent: biased.max(1) - 16383 - 63 - shift as i32,
    })
}

/// Rounds `wide * 2^exponent` to a 64-bit significand, ties to even.
fn round_wide(negative: bool, wide: u128, exponent: i32) -> LongDouble {
    let width = 128 - wide.leading_zeros();
    let (significand, exponent) = if width <= 64 {
        let shift = 64 - width;
        ((wide << shift) as u64, exponent - shift as i32)
    } else {
        let shift = width - 64;
        let kept = wide >> shift;
        let rest = wide & ((1u128 << shift) - 1);
        let half = 1u128 << (shift - 1);
        let rounded = if rest > half || (rest == half && kept & 1 == 1) {
            kept + 1
        } else {
            kept
        };
        if rounded >> 64 != 0 {
            ((rounded >> 1) as u64, exponent + shift as i32 + 1)
        } else {
            (rounded as u64, exponent + shift as i32)
        }
    };
    LongDouble(Repr::Finite {
        negative,
        significand,
        exponent,
    })
}

/// The double nearest `significand * 2^exponent`, ties to even, with gradual underflow.
pub(super) fn significand_to_f64(significand: u64, exponent: i32) -> f64 {
    // The value lies in [2^top, 2^(top + 1)).
    let top = exponent + 63;
    if top > 1023 {
        return f64::INFINITY;
    }
    if top >= -1022 {
        // A normal double keeps 53 bits. Adding the rounded significand to the exponent field
        // carries a round-up to 2^53 into the next binade, and from the largest one to infinity.
        let kept = significand >> 11;
        let rest = significand & 0x7ff;
        let rounded = kept + u64::from(rest > 0x400 || (rest == 0x400 && kept & 1 == 1));
        let biased = (top + 1023) as u64;
        return f64::from_bits((biased << 52) + (rounded - (1 << 52)));
    }
    // A subnormal double keeps fewer bits, down to its 2^-1074 unit.
    let dropped = 11 + (-1022 - top) as u32;
    if dropped > 65 {
        return 0.0;
    }
    let wide = significand as u128;
    let kept = wide >> dropped;
    let rest = wide & ((1u128 << dropped) - 1);
    let half = 1u128 << (dropped - 1);
    let rounded = if rest > half || (rest == half && kept & 1 == 1) {
        kept + 1
    } else {
        kept
    };
    scale(rounded as f64, exponent + dropped as i32)
}

/// `value * 2^power`, exact whenever the result is representable.
fn scale(mut value: f64, mut power: i32) -> f64 {
    let step = 2f64.powi(600);
    let inverse = 2f64.powi(-600);
    while power > 600 {
        value *= step;
        power -= 600;
    }
    while power < -600 {
        value *= inverse;
        power += 600;
    }
    value * 2f64.powi(power)
}
