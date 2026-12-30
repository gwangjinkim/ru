//! `long double` where it is a plain double, as on Apple's ARM machines. GNU R's sums, means,
//! modulo, number reader and distributions then round every step to a double, and so must these.
//!
//! Clang fuses a product with the addition it feeds, inside one expression, on machines whose
//! baseline has the instruction. [`LongDouble::plus_product`] is that step.

use std::ops::{Add, AddAssign, Div, Mul, Sub};

#[derive(Clone, Copy, Debug, PartialEq, PartialOrd)]
pub struct LongDouble(f64);

/// Whether the C compiler GNU R is built with fuses `a + b * c`.
const FUSES: bool = cfg!(any(
    fused_products,
    all(target_arch = "aarch64", target_vendor = "apple")
));

impl LongDouble {
    pub const ZERO: LongDouble = LongDouble(0.0);

    pub fn to_f64(self) -> f64 {
        self.0
    }

    pub fn is_finite(self) -> bool {
        self.0.is_finite()
    }

    /// The value when it is finite.
    pub fn finite(self) -> Option<LongDouble> {
        self.0.is_finite().then_some(self)
    }

    pub fn from_i64(value: i64) -> LongDouble {
        LongDouble(value as f64)
    }

    pub fn from_u64(value: u64) -> LongDouble {
        LongDouble(value as f64)
    }

    /// `significand * 2^exponent`.
    pub fn from_parts(significand: u64, exponent: i32) -> LongDouble {
        LongDouble(significand as f64 * 2f64.powi(exponent))
    }

    pub fn sqrt(self) -> LongDouble {
        LongDouble(self.0.sqrt())
    }

    pub fn exp(self) -> LongDouble {
        LongDouble(self.0.exp())
    }

    pub fn ln(self) -> LongDouble {
        LongDouble(self.0.ln())
    }

    /// `log(1 - self)`.
    pub fn ln_of_complement(self) -> LongDouble {
        LongDouble((-self.0).ln_1p())
    }

    pub fn floor(self) -> LongDouble {
        LongDouble(self.0.floor())
    }

    pub fn nearbyint(self) -> LongDouble {
        LongDouble(self.0.round_ties_even())
    }

    /// `self + a * b`, in one rounding where the C compiler fuses the two.
    #[inline(always)]
    pub fn plus_product(self, a: LongDouble, b: LongDouble) -> LongDouble {
        LongDouble(if FUSES {
            a.0.mul_add(b.0, self.0)
        } else {
            self.0 + a.0 * b.0
        })
    }
}

impl From<f64> for LongDouble {
    fn from(value: f64) -> LongDouble {
        LongDouble(value)
    }
}

impl Add for LongDouble {
    type Output = LongDouble;

    #[inline(always)]
    fn add(self, other: LongDouble) -> LongDouble {
        LongDouble(self.0 + other.0)
    }
}

impl AddAssign<f64> for LongDouble {
    #[inline(always)]
    fn add_assign(&mut self, value: f64) {
        self.0 += value;
    }
}

impl Sub for LongDouble {
    type Output = LongDouble;

    #[inline(always)]
    fn sub(self, other: LongDouble) -> LongDouble {
        LongDouble(self.0 - other.0)
    }
}

impl Mul for LongDouble {
    type Output = LongDouble;

    #[inline(always)]
    fn mul(self, other: LongDouble) -> LongDouble {
        LongDouble(self.0 * other.0)
    }
}

impl Div for LongDouble {
    type Output = LongDouble;

    #[inline(always)]
    fn div(self, other: LongDouble) -> LongDouble {
        LongDouble(self.0 / other.0)
    }
}

impl Div<usize> for LongDouble {
    type Output = LongDouble;

    fn div(self, count: usize) -> LongDouble {
        LongDouble(self.0 / count as f64)
    }
}
