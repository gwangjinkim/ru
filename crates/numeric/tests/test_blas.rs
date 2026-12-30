//! `numeric::blas` against a reference BLAS, bit for bit, on random shapes, steps and values with
//! zeros of both signs among them. `RU_REFERENCE_BLAS` names the library, which must be the
//! reference implementation compiled as GNU R's is; without one the test says so and passes.

#![allow(clippy::too_many_arguments)]

use {
    numeric::blas::{self, Side, Triangle},
    std::ffi::{CString, c_char, c_void},
};

type I = *const i32;
type D = *const f64;
type T = *const c_char;

struct Random(u64);

impl Random {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0.wrapping_mul(0x2545_f491_4f6c_dd1d)
    }

    fn below(&mut self, limit: usize) -> usize {
        (self.next() >> 33) as usize % limit
    }

    fn yes(&mut self) -> bool {
        self.below(2) == 0
    }

    /// Entries of mixed size; `zeros` of a hundred are a zero of either sign.
    fn values(&mut self, count: usize, zeros: usize) -> Vec<f64> {
        (0..count)
            .map(|_| {
                let sign = if self.yes() { 1.0 } else { -1.0 };
                if self.below(100) < zeros {
                    return 0.0 * sign;
                }
                sign * (0.1 + self.below(1 << 30) as f64 / f64::from(1 << 28))
            })
            .collect()
    }

    fn scale(&mut self) -> f64 {
        [1.0, -1.0, 0.0, 0.7, -1.3][self.below(5)]
    }

    fn size(&mut self, large: bool) -> usize {
        if large {
            1 + self.below(330)
        } else {
            1 + self.below(40)
        }
    }
}

unsafe fn routine(library: *mut c_void, name: &str) -> *mut c_void {
    let name = CString::new(name).unwrap();
    let found = unsafe { libc::dlsym(library, name.as_ptr()) };
    assert!(!found.is_null());
    found
}

fn check(name: &str, what: &str, ours: &[f64], theirs: &[f64]) {
    for (index, (ours, theirs)) in ours.iter().zip(theirs).enumerate() {
        assert!(
            ours.to_bits() == theirs.to_bits(),
            "{name} {what}: entry {index} is {ours:e}, the reference has {theirs:e}"
        );
    }
}

fn letter(yes: bool, one: &'static std::ffi::CStr, other: &'static std::ffi::CStr) -> T {
    if yes { one.as_ptr() } else { other.as_ptr() }
}

#[test]
fn has_the_bits_of_the_reference() {
    let Ok(path) = std::env::var("RU_REFERENCE_BLAS") else {
        eprintln!("RU_REFERENCE_BLAS names no library, nothing is compared");
        return;
    };
    let path = CString::new(path).unwrap();
    let library = unsafe { libc::dlopen(path.as_ptr(), libc::RTLD_NOW) };
    assert!(!library.is_null(), "the reference BLAS does not load");
    let rounds: usize = std::env::var("RU_ROUNDS")
        .ok()
        .and_then(|rounds| rounds.parse().ok())
        .unwrap_or(300);
    let mut random = Random(0x9e37_79b9_7f4a_7c15);
    for round in 0..rounds {
        let large = round % 4 == 0;
        unsafe {
            products(library, &mut random, large);
            squares(library, &mut random, large);
            triangles(library, &mut random, large);
            vectors(library, &mut random, large);
        }
    }
}

unsafe fn products(library: *mut c_void, random: &mut Random, large: bool) {
    let dgemm: unsafe extern "C" fn(T, T, I, I, I, D, D, I, D, I, D, *mut f64, I, usize, usize) =
        unsafe { std::mem::transmute(routine(library, "dgemm_")) };
    let (m, n, k) = (random.size(large), random.size(large), random.size(large));
    let (turn_a, turn_b) = (random.yes(), random.yes());
    let (alpha, beta) = (random.scale(), random.scale());
    let lda = if turn_a { k } else { m } + random.below(4);
    let ldb = if turn_b { n } else { k } + random.below(4);
    let ldc = m + random.below(4);
    let a = random.values(lda * if turn_a { m } else { k }, 3);
    let b = random.values(ldb * if turn_b { k } else { n }, 3);
    let mut ours = random.values(ldc * n, 3);
    let mut theirs = ours.clone();
    let int = |value: usize| value as i32;
    unsafe {
        blas::dgemm(
            turn_a,
            turn_b,
            m,
            n,
            k,
            alpha,
            a.as_ptr(),
            lda,
            b.as_ptr(),
            ldb,
            beta,
            ours.as_mut_ptr(),
            ldc,
        );
        dgemm(
            letter(turn_a, c"T", c"N"),
            letter(turn_b, c"T", c"N"),
            &int(m),
            &int(n),
            &int(k),
            &alpha,
            a.as_ptr(),
            &int(lda),
            b.as_ptr(),
            &int(ldb),
            &beta,
            theirs.as_mut_ptr(),
            &int(ldc),
            1,
            1,
        );
    }
    let what = format!("{turn_a} {turn_b} {m} {n} {k} {alpha} {beta}");
    check("dgemm", &what, &ours, &theirs);
}

unsafe fn squares(library: *mut c_void, random: &mut Random, large: bool) {
    let dsyrk: unsafe extern "C" fn(T, T, I, I, D, D, I, D, *mut f64, I, usize, usize) =
        unsafe { std::mem::transmute(routine(library, "dsyrk_")) };
    let dsyr2k: unsafe extern "C" fn(T, T, I, I, D, D, I, D, I, D, *mut f64, I, usize, usize) =
        unsafe { std::mem::transmute(routine(library, "dsyr2k_")) };
    let (n, k) = (random.size(large), random.size(large));
    let (upper, turn) = (random.yes(), random.yes());
    let (alpha, beta) = (random.scale(), random.scale());
    let lda = if turn { k } else { n } + random.below(4);
    let ldc = n + random.below(4);
    let zeros = [0, 2, 60][random.below(3)];
    let a = random.values(lda * if turn { n } else { k }, zeros);
    let b = random.values(a.len(), zeros);
    let start = random.values(ldc * n, 3);
    let triangle = if upper {
        Triangle::Upper
    } else {
        Triangle::Lower
    };
    let (uplo, trans) = (letter(upper, c"U", c"L"), letter(turn, c"T", c"N"));
    let int = |value: usize| value as i32;
    let what = format!("{triangle:?} {turn} {n} {k} {alpha} {beta} {zeros}");
    let (mut ours, mut theirs) = (start.clone(), start.clone());
    unsafe {
        blas::dsyrk(
            triangle,
            turn,
            n,
            k,
            alpha,
            a.as_ptr(),
            lda,
            beta,
            ours.as_mut_ptr(),
            ldc,
        );
        dsyrk(
            uplo,
            trans,
            &int(n),
            &int(k),
            &alpha,
            a.as_ptr(),
            &int(lda),
            &beta,
            theirs.as_mut_ptr(),
            &int(ldc),
            1,
            1,
        );
    }
    check("dsyrk", &what, &ours, &theirs);
    let (mut ours, mut theirs) = (start.clone(), start);
    unsafe {
        blas::dsyr2k(
            triangle,
            turn,
            n,
            k,
            alpha,
            a.as_ptr(),
            lda,
            b.as_ptr(),
            lda,
            beta,
            ours.as_mut_ptr(),
            ldc,
        );
        dsyr2k(
            uplo,
            trans,
            &int(n),
            &int(k),
            &alpha,
            a.as_ptr(),
            &int(lda),
            b.as_ptr(),
            &int(lda),
            &beta,
            theirs.as_mut_ptr(),
            &int(ldc),
            1,
            1,
        );
    }
    check("dsyr2k", &what, &ours, &theirs);
}

unsafe fn triangles(library: *mut c_void, random: &mut Random, large: bool) {
    type Triangular =
        unsafe extern "C" fn(T, T, T, T, I, I, D, D, I, *mut f64, I, usize, usize, usize, usize);
    let (dtrsm, dtrmm): (Triangular, Triangular) = unsafe {
        (
            std::mem::transmute(routine(library, "dtrsm_")),
            std::mem::transmute(routine(library, "dtrmm_")),
        )
    };
    for case in 0..16 {
        let bit = |bit: usize| case >> bit & 1 == 1;
        let (left, upper, turn, unit) = (bit(0), bit(1), bit(2), bit(3));
        let (m, n) = (random.size(large), random.size(large));
        let alpha = random.scale();
        let order = if left { m } else { n };
        let (lda, ldb) = (order + random.below(4), m + random.below(4));
        let zeros = [0, 2, 60][random.below(3)];
        let mut a = random.values(lda * order, zeros);
        for (index, value) in a.iter_mut().enumerate() {
            // A dominant diagonal, so that nothing overflows.
            *value *= 0.01;
            if index % lda == index / lda {
                *value = 1.5 + *value;
            }
        }
        let mut start = random.values(ldb * n, zeros);
        if random.yes() {
            // The start of an inverse: columns that begin with zeros.
            for (index, value) in start.iter_mut().enumerate() {
                if index % ldb < index / ldb {
                    *value = 0.0;
                }
            }
        }
        let side = if left { Side::Left } else { Side::Right };
        let triangle = if upper {
            Triangle::Upper
        } else {
            Triangle::Lower
        };
        let int = |value: usize| value as i32;
        let what = format!("{side:?} {triangle:?} {turn} {unit} {m} {n} {alpha} {zeros}");
        for (name, theirs_by, solves) in [("dtrsm", dtrsm, true), ("dtrmm", dtrmm, false)] {
            let (mut ours, mut theirs) = (start.clone(), start.clone());
            unsafe {
                let by = if solves { blas::dtrsm } else { blas::dtrmm };
                by(
                    side,
                    triangle,
                    turn,
                    unit,
                    m,
                    n,
                    alpha,
                    a.as_ptr(),
                    lda,
                    ours.as_mut_ptr(),
                    ldb,
                );
                theirs_by(
                    letter(left, c"L", c"R"),
                    letter(upper, c"U", c"L"),
                    letter(turn, c"T", c"N"),
                    letter(unit, c"U", c"N"),
                    &int(m),
                    &int(n),
                    &alpha,
                    a.as_ptr(),
                    &int(lda),
                    theirs.as_mut_ptr(),
                    &int(ldb),
                    1,
                    1,
                    1,
                    1,
                );
            }
            check(name, &what, &ours, &theirs);
        }
    }
}

unsafe fn vectors(library: *mut c_void, random: &mut Random, large: bool) {
    let dgemv: unsafe extern "C" fn(T, I, I, D, D, I, D, I, D, *mut f64, I, usize) =
        unsafe { std::mem::transmute(routine(library, "dgemv_")) };
    let dsymv: unsafe extern "C" fn(T, I, D, D, I, D, I, D, *mut f64, I, usize) =
        unsafe { std::mem::transmute(routine(library, "dsymv_")) };
    let (m, n) = (random.size(large), random.size(large));
    let turn = random.yes();
    let (alpha, beta) = (random.scale(), random.scale());
    let lda = m.max(n) + random.below(4);
    let a = random.values(lda * lda, 3);
    let steps = [1, 1, 1, 2, -1, -3];
    let (x_step, y_step) = (steps[random.below(6)], steps[random.below(6)]);
    let x = random.values(3 * lda, 3);
    let start = random.values(3 * lda, 3);
    let int = |value: usize| value as i32;
    let what = format!("{turn} {m} {n} {alpha} {beta} {x_step} {y_step}");
    let (mut ours, mut theirs) = (start.clone(), start.clone());
    unsafe {
        blas::dgemv(
            turn,
            m,
            n,
            alpha,
            a.as_ptr(),
            lda,
            x.as_ptr(),
            x_step,
            beta,
            ours.as_mut_ptr(),
            y_step,
        );
        dgemv(
            letter(turn, c"T", c"N"),
            &int(m),
            &int(n),
            &alpha,
            a.as_ptr(),
            &int(lda),
            x.as_ptr(),
            &(x_step as i32),
            &beta,
            theirs.as_mut_ptr(),
            &(y_step as i32),
            1,
        );
    }
    check("dgemv", &what, &ours, &theirs);
    let (mut ours, mut theirs) = (start.clone(), start);
    let triangle = if turn {
        Triangle::Upper
    } else {
        Triangle::Lower
    };
    unsafe {
        blas::dsymv(
            triangle,
            n,
            alpha,
            a.as_ptr(),
            lda,
            x.as_ptr(),
            x_step,
            beta,
            ours.as_mut_ptr(),
            y_step,
        );
        dsymv(
            letter(turn, c"U", c"L"),
            &int(n),
            &alpha,
            a.as_ptr(),
            &int(lda),
            x.as_ptr(),
            &(x_step as i32),
            &beta,
            theirs.as_mut_ptr(),
            &(y_step as i32),
            1,
        );
    }
    check("dsymv", &what, &ours, &theirs);
}
