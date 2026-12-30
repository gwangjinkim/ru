# oracle: library-dependent
# LAPACK works in blocks, and ry's BLAS in blocks of its own, so matrices on both sides of the
# limits are solved. Each result prints a digest of all its bits and its first and last entry.
bits <- function(name, x) {
  x <- unlist(x)
  bytes <- as.integer(writeBin(as.vector(x), raw()))
  cat(name, length(x), sum(bytes * (seq_along(bytes) %% 65521)) %% 2147483647,
      sprintf("%a", x[c(1, length(x))]), "\n")
}
set.seed(42)
for (n in c(3, 17, 49, 63, 66, 97, 130)) {
  m <- matrix(rnorm(n * n), n)
  s <- crossprod(m) + diag(n)
  r <- matrix(rnorm(n * 7), n)
  bits(paste("solve", n), solve(m))
  bits(paste("solve(b)", n), solve(m, r))
  bits(paste("chol", n), chol(s))
  bits(paste("chol2inv", n), chol2inv(chol(s)))
  bits(paste("determinant", n), determinant(m)$modulus)
  bits(paste("rcond", n), rcond(m))
  bits(paste("backsolve", n), backsolve(chol(s), r))
  bits(paste("backsolve(transpose)", n), backsolve(chol(s), r, transpose = TRUE))
  bits(paste("forwardsolve", n), forwardsolve(t(chol(s)), r))
  q <- qr(m, LAPACK = TRUE)
  bits(paste("qr", n), q$qr)
  bits(paste("qr.coef", n), qr.coef(q, r))
  bits(paste("eigen(symmetric)", n), eigen(s))
  bits(paste("eigen(values)", n), Mod(eigen(m)$values))
  bits(paste("svd", n), svd(m))
}
# Zeros, whose terms the reference leaves out.
m <- matrix(0, 80, 80)
m[cbind(1:80, 80:1)] <- 1:80
bits("permutation", solve(m))
bits("negative", solve(diag(100) * -1))
m[3, ] <- m[4, ]
print(tryCatch(solve(m), error = conditionMessage))
print(tryCatch(chol(-diag(3)), error = conditionMessage))
