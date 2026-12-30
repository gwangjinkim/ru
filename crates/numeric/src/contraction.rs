//! The fused operations `#[contract]` writes, see the crate of that name.

use crate::long_double::LongDouble;

/// Numbers whose products `#[contract]` can meet. Whole numbers have nothing to round.
pub trait Contract: Sized {
    const ZERO: Self;
    /// `self * b + c`
    fn product_plus(self, b: Self, c: Self) -> Self;
    /// `self * b - c`
    fn product_minus(self, b: Self, c: Self) -> Self;
    /// `self - a * b`
    fn minus_product(self, a: Self, b: Self) -> Self;
}

impl Contract for f64 {
    const ZERO: f64 = 0.0;
    #[inline(always)]
    fn product_plus(self, b: f64, c: f64) -> f64 {
        self.mul_add(b, c)
    }
    #[inline(always)]
    fn product_minus(self, b: f64, c: f64) -> f64 {
        self.mul_add(b, -c)
    }
    #[inline(always)]
    fn minus_product(self, a: f64, b: f64) -> f64 {
        (-a).mul_add(b, self)
    }
}

macro_rules! plainly {
    ($($number:ty),*) => {$(
        impl Contract for $number {
            const ZERO: Self = 0;
            #[inline(always)]
            fn product_plus(self, b: Self, c: Self) -> Self {
                self * b + c
            }
            #[inline(always)]
            fn product_minus(self, b: Self, c: Self) -> Self {
                self * b - c
            }
            #[inline(always)]
            fn minus_product(self, a: Self, b: Self) -> Self {
                self - a * b
            }
        }
    )*};
}
plainly!(i32, i64, u32, u64, usize, isize, i128, u128);

impl Contract for LongDouble {
    const ZERO: Self = LongDouble::ZERO;
    #[inline(always)]
    fn product_plus(self, b: Self, c: Self) -> Self {
        c.plus_product(self, b)
    }
    #[inline(always)]
    fn product_minus(self, b: Self, c: Self) -> Self {
        (LongDouble::ZERO - c).plus_product(self, b)
    }
    #[inline(always)]
    fn minus_product(self, a: Self, b: Self) -> Self {
        self.plus_product(LongDouble::ZERO - a, b)
    }
}

/// `a * b + c`
#[inline(always)]
pub fn product_plus<T: Contract>(a: T, b: T, c: T) -> T {
    a.product_plus(b, c)
}
/// `a * b - c`
#[inline(always)]
pub fn product_minus<T: Contract>(a: T, b: T, c: T) -> T {
    a.product_minus(b, c)
}
/// `-(a * b) - c`
#[inline(always)]
pub fn minus_product_minus<T: Contract + std::ops::Neg<Output = T>>(a: T, b: T, c: T) -> T {
    (-c).minus_product(a, b)
}
/// `c + a * b`
#[inline(always)]
pub fn plus_product<T: Contract>(c: T, a: T, b: T) -> T {
    a.product_plus(b, c)
}
/// `c - a * b`
#[inline(always)]
pub fn minus_product<T: Contract>(c: T, a: T, b: T) -> T {
    c.minus_product(a, b)
}
