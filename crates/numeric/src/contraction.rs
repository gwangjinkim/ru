//! The fused operations `#[contract]` writes, see the crate of that name.

use crate::long_double::LongDouble;

/// Whether `#[contract]` fuses here.
pub const FUSES: bool = cfg!(any(
    fused_products,
    all(target_arch = "aarch64", target_vendor = "apple")
));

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

/// Marks the terms of a sum of products that Clang adds up in blocks, see `#[contract]`.
#[inline(always)]
pub fn blocks<T: IntoIterator>(terms: T) -> T::IntoIter {
    terms.into_iter()
}

/// [`blocks`] of four terms rather than eight.
#[inline(always)]
pub fn fours<T: IntoIterator>(terms: T) -> T::IntoIter {
    terms.into_iter()
}

/// [`blocks`] of sixteen terms.
#[inline(always)]
pub fn sixteens<T: IntoIterator>(terms: T) -> T::IntoIter {
    terms.into_iter()
}

/// [`blocks`] in a loop whose vector code Clang only enters with at least `least` terms, because
/// it first has to find out that the arrays do not overlap.
#[inline(always)]
pub fn blocks_from<T: IntoIterator>(_least: usize, terms: T) -> T::IntoIter {
    terms.into_iter()
}

/// The terms, and how many of them stand in whole blocks of `size`: none if there are fewer than
/// `least`.
#[inline(always)]
pub fn whole_blocks<T: Iterator>(terms: T, size: usize, least: usize) -> (T, usize) {
    let count = terms.size_hint().0;
    let whole = if count < least {
        0
    } else {
        count - count % size
    };
    (terms, whole)
}

/// A product that is rounded before it is added.
#[inline(always)]
pub fn rounded<T>(product: T) -> T {
    product
}

/// The sum of the products whose factors `factors` gives, as Clang's vector code adds them up.
#[inline(always)]
pub fn add_in_blocks<T: Iterator, F>(terms: T, size: usize, least: usize, mut factors: F) -> f64
where
    F: FnMut(T::Item) -> (f64, f64),
{
    let (terms, whole) = whole_blocks(terms, size, least);
    let mut sum = 0.0;
    for (position, term) in terms.enumerate() {
        let (a, b) = factors(term);
        sum = if position < whole {
            sum + a * b
        } else {
            a.mul_add(b, sum)
        };
    }
    sum
}
