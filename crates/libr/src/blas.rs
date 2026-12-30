//! The BLAS routines ry has versions of its own of, exported under their Fortran names.
//!
//! A LAPACK or a compiled package looks a routine up among the libraries loaded for everyone
//! before it asks its own BLAS, and libR is one of them, so these serve it on Linux. They give
//! the bits of the reference BLAS (`numeric::blas`). macOS binds a routine to the library the
//! linker found it in, so there `interp::linalg` hands them to LAPACK itself.

use {
    numeric::fortran_blas,
    std::ffi::{c_char, c_int},
};

unsafe extern "C" {
    /// In `native.c`.
    fn xerbla_(routine: *const c_char, info: *const c_int, length: usize);
}

/// Has the routines report a wrong argument the way GNU R's libR does.
pub fn report_errors() {
    fortran_blas::set_xerbla(xerbla_);
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn dgemm_(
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
    fortran_blas::dgemm(turn_a, turn_b, m, n, k, alpha, a, lda, b, ldb, beta, c, ldc);
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn dsyrk_(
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
    fortran_blas::dsyrk(uplo, turn, n, k, alpha, a, lda, beta, c, ldc);
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn dsyr2k_(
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
    fortran_blas::dsyr2k(uplo, turn, n, k, alpha, a, lda, b, ldb, beta, c, ldc);
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn dtrsm_(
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
    fortran_blas::dtrsm(side, uplo, turn, unit, m, n, alpha, a, lda, b, ldb);
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn dtrmm_(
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
    fortran_blas::dtrmm(side, uplo, turn, unit, m, n, alpha, a, lda, b, ldb);
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn dgemv_(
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
    fortran_blas::dgemv(turn, m, n, alpha, a, lda, x, x_step, beta, y, y_step);
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn dsymv_(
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
    fortran_blas::dsymv(uplo, n, alpha, a, lda, x, x_step, beta, y, y_step);
}
