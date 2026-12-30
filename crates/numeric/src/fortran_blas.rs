//! [`blas`] with the Fortran interface, which LAPACK and compiled packages call. An argument out
//! of its range is reported to `xerbla_`, as in the reference, and the routine does nothing.

use {
    crate::blas::{self, Side, Triangle},
    std::ffi::{c_char, c_int},
};

unsafe extern "C" fn unreported(_routine: *const c_char, _info: *const c_int, _length: usize) {}

/// The error handler the routines call.
pub type Xerbla = unsafe extern "C" fn(*const c_char, *const c_int, usize);

static XERBLA: std::sync::OnceLock<Xerbla> = std::sync::OnceLock::new();

/// Names the error handler, once.
pub fn set_xerbla(handler: Xerbla) {
    XERBLA.get_or_init(|| handler);
}

/// Whether every argument is in its range: `ranges` pairs each check with its argument's number.
fn valid(routine: &[u8; 6], ranges: &[(bool, c_int)]) -> bool {
    let Some(&(_, info)) = ranges.iter().find(|(valid, _)| !valid) else {
        return true;
    };
    let handler = XERBLA.get().copied().unwrap_or(unreported);
    // SAFETY: the handler reads the name and the number.
    unsafe { handler(routine.as_ptr().cast(), &info, routine.len()) };
    false
}

/// A letter option in upper case.
unsafe fn option(letter: *const c_char) -> u8 {
    // SAFETY: the caller's.
    unsafe { *letter.cast::<u8>() }.to_ascii_uppercase()
}

fn is_turn(letter: u8) -> bool {
    matches!(letter, b'N' | b'T' | b'C')
}

fn triangle(letter: u8) -> Triangle {
    if letter == b'U' {
        Triangle::Upper
    } else {
        Triangle::Lower
    }
}

/// `dgemm`.
///
/// # Safety
///
/// The arguments are those of the Fortran routine.
pub unsafe extern "C" fn dgemm(
    turn_a: *const c_char,
    turn_b: *const c_char,
    m: *const c_int,
    n: *const c_int,
    k: *const c_int,
    alpha: *const f64,
    a: *const f64,
    lda: *const c_int,
    b: *const f64,
    ldb: *const c_int,
    beta: *const f64,
    c: *mut f64,
    ldc: *const c_int,
) {
    // SAFETY: the caller's, throughout.
    unsafe {
        let (turn_a, turn_b) = (option(turn_a), option(turn_b));
        let (m, n, k, lda, ldb, ldc) = (*m, *n, *k, *lda, *ldb, *ldc);
        let (a_rows, b_rows) = (
            if turn_a == b'N' { m } else { k },
            if turn_b == b'N' { k } else { n },
        );
        if !valid(
            b"DGEMM ",
            &[
                (is_turn(turn_a), 1),
                (is_turn(turn_b), 2),
                (m >= 0, 3),
                (n >= 0, 4),
                (k >= 0, 5),
                (lda >= a_rows.max(1), 8),
                (ldb >= b_rows.max(1), 10),
                (ldc >= m.max(1), 13),
            ],
        ) {
            return;
        }
        blas::dgemm(
            turn_a != b'N',
            turn_b != b'N',
            m as usize,
            n as usize,
            k as usize,
            *alpha,
            a,
            lda as usize,
            b,
            ldb as usize,
            *beta,
            c,
            ldc as usize,
        );
    }
}

/// `dsyrk`.
///
/// # Safety
///
/// As for [`dgemm`].
pub unsafe extern "C" fn dsyrk(
    uplo: *const c_char,
    turn: *const c_char,
    n: *const c_int,
    k: *const c_int,
    alpha: *const f64,
    a: *const f64,
    lda: *const c_int,
    beta: *const f64,
    c: *mut f64,
    ldc: *const c_int,
) {
    // SAFETY: the caller's, throughout.
    unsafe {
        let (uplo, turn) = (option(uplo), option(turn));
        let (n, k, lda, ldc) = (*n, *k, *lda, *ldc);
        let a_rows = if turn == b'N' { n } else { k };
        if !valid(
            b"DSYRK ",
            &[
                (matches!(uplo, b'U' | b'L'), 1),
                (is_turn(turn), 2),
                (n >= 0, 3),
                (k >= 0, 4),
                (lda >= a_rows.max(1), 7),
                (ldc >= n.max(1), 10),
            ],
        ) {
            return;
        }
        blas::dsyrk(
            triangle(uplo),
            turn != b'N',
            n as usize,
            k as usize,
            *alpha,
            a,
            lda as usize,
            *beta,
            c,
            ldc as usize,
        );
    }
}

/// `dsyr2k`.
///
/// # Safety
///
/// As for [`dgemm`].
pub unsafe extern "C" fn dsyr2k(
    uplo: *const c_char,
    turn: *const c_char,
    n: *const c_int,
    k: *const c_int,
    alpha: *const f64,
    a: *const f64,
    lda: *const c_int,
    b: *const f64,
    ldb: *const c_int,
    beta: *const f64,
    c: *mut f64,
    ldc: *const c_int,
) {
    // SAFETY: the caller's, throughout.
    unsafe {
        let (uplo, turn) = (option(uplo), option(turn));
        let (n, k, lda, ldb, ldc) = (*n, *k, *lda, *ldb, *ldc);
        let rows = if turn == b'N' { n } else { k };
        if !valid(
            b"DSYR2K",
            &[
                (matches!(uplo, b'U' | b'L'), 1),
                (is_turn(turn), 2),
                (n >= 0, 3),
                (k >= 0, 4),
                (lda >= rows.max(1), 7),
                (ldb >= rows.max(1), 9),
                (ldc >= n.max(1), 12),
            ],
        ) {
            return;
        }
        blas::dsyr2k(
            triangle(uplo),
            turn != b'N',
            n as usize,
            k as usize,
            *alpha,
            a,
            lda as usize,
            b,
            ldb as usize,
            *beta,
            c,
            ldc as usize,
        );
    }
}

macro_rules! triangular {
    ($($name:ident, $title:literal;)*) => {$(
        #[doc = concat!("`", stringify!($name), "`.")]
        ///
        /// # Safety
        ///
        /// As for [`dgemm`].
        pub unsafe extern "C" fn $name(
            side: *const c_char,
            uplo: *const c_char,
            turn: *const c_char,
            unit: *const c_char,
            m: *const c_int,
            n: *const c_int,
            alpha: *const f64,
            a: *const f64,
            lda: *const c_int,
            b: *mut f64,
            ldb: *const c_int,
        ) {
            // SAFETY: the caller's, throughout.
            unsafe {
                let (side, uplo) = (option(side), option(uplo));
                let (turn, unit) = (option(turn), option(unit));
                let (m, n, lda, ldb) = (*m, *n, *lda, *ldb);
                let order = if side == b'L' { m } else { n };
                if !valid($title, &[
                    (matches!(side, b'L' | b'R'), 1),
                    (matches!(uplo, b'U' | b'L'), 2),
                    (is_turn(turn), 3),
                    (matches!(unit, b'U' | b'N'), 4),
                    (m >= 0, 5),
                    (n >= 0, 6),
                    (lda >= order.max(1), 9),
                    (ldb >= m.max(1), 11),
                ]) {
                    return;
                }
                blas::$name(
                    if side == b'L' { Side::Left } else { Side::Right },
                    triangle(uplo),
                    turn != b'N',
                    unit == b'U',
                    m as usize,
                    n as usize,
                    *alpha,
                    a,
                    lda as usize,
                    b,
                    ldb as usize,
                );
            }
        }
    )*};
}
triangular! {
    dtrsm, b"DTRSM ";
    dtrmm, b"DTRMM ";
}

/// `dgemv`.
///
/// # Safety
///
/// As for [`dgemm`].
pub unsafe extern "C" fn dgemv(
    turn: *const c_char,
    m: *const c_int,
    n: *const c_int,
    alpha: *const f64,
    a: *const f64,
    lda: *const c_int,
    x: *const f64,
    x_step: *const c_int,
    beta: *const f64,
    y: *mut f64,
    y_step: *const c_int,
) {
    // SAFETY: the caller's, throughout.
    unsafe {
        let turn = option(turn);
        let (m, n, lda, x_step, y_step) = (*m, *n, *lda, *x_step, *y_step);
        if !valid(
            b"DGEMV ",
            &[
                (is_turn(turn), 1),
                (m >= 0, 2),
                (n >= 0, 3),
                (lda >= m.max(1), 6),
                (x_step != 0, 8),
                (y_step != 0, 11),
            ],
        ) {
            return;
        }
        blas::dgemv(
            turn != b'N',
            m as usize,
            n as usize,
            *alpha,
            a,
            lda as usize,
            x,
            x_step as isize,
            *beta,
            y,
            y_step as isize,
        );
    }
}

/// `dsymv`.
///
/// # Safety
///
/// As for [`dgemm`].
pub unsafe extern "C" fn dsymv(
    uplo: *const c_char,
    n: *const c_int,
    alpha: *const f64,
    a: *const f64,
    lda: *const c_int,
    x: *const f64,
    x_step: *const c_int,
    beta: *const f64,
    y: *mut f64,
    y_step: *const c_int,
) {
    // SAFETY: the caller's, throughout.
    unsafe {
        let uplo = option(uplo);
        let (n, lda, x_step, y_step) = (*n, *lda, *x_step, *y_step);
        if !valid(
            b"DSYMV ",
            &[
                (matches!(uplo, b'U' | b'L'), 1),
                (n >= 0, 2),
                (lda >= n.max(1), 5),
                (x_step != 0, 7),
                (y_step != 0, 10),
            ],
        ) {
            return;
        }
        blas::dsymv(
            triangle(uplo),
            n as usize,
            *alpha,
            a,
            lda as usize,
            x,
            x_step as isize,
            *beta,
            y,
            y_step as isize,
        );
    }
}
