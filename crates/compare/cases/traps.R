# Cases the fastest Lisp attempt (r-cl) got wrong. Expected values are from GNU R 4.3.3.
# Each line prints TRUE when the engine agrees with GNU R.

# Redefined operators must be honoured, not compiled away.
print(identical(local({ `+` <- function(a, b) 42; 1 + 2 }), 42))

# Attributes survive arithmetic.
print(identical(names(c(a = 1, b = 2) * 2), c("a", "b")))

# An unused argument is never evaluated, even without substitute() or missing().
print(identical((function(x, y) x)(1, stop("never forced")), 1))

# A callee may rewrite its caller's variables.
g <- function() assign("z", 5, envir = parent.frame())
h <- function() { z <- 1; g(); z }
print(identical(h(), 5))

# Integer overflow gives NA, not a wrapped number or a crash.
print(identical(suppressWarnings(2147483647L + 1L), NA_integer_))

# NA and NaN stay distinct.
print(identical(c(is.nan(NA_real_), is.nan(NaN)), c(FALSE, TRUE)))

# Inlining one helper twice must not reuse the first call's result.
# r-cl returned about 207482419: the second u01() call saw stale state.
u01 <- function(state) {
  state <- (16807 * state) %% 2147483647
  c(state, (state + 0.5) / 2147483647.5)
}
next_normal <- function(state) {
  t <- u01(state); state <- t[1L]; u1 <- t[2L]
  t <- u01(state); state <- t[1L]; u2 <- t[2L]
  c(state, sqrt(-2 * log(u1)) * cos(6.283185307179586 * u2))
}
t <- next_normal(12345)
print(isTRUE(all.equal(t[1L] + t[2L], 1790989825.08874)))
