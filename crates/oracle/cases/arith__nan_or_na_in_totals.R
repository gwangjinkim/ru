# Which of NA and NaN a total gives when both are in it, and functions near zero.
kind <- function(x) ifelse(is.nan(x), "NaN", ifelse(is.na(x), "NA", "number"))
fresh <- NA_real_
used <- NA_real_ + 0
for (missing in c(fresh, used)) for (pair in list(c(missing, NaN), c(NaN, missing))) {
  x <- c(1, pair, 2)
  print(kind(c(sum(x), prod(x), mean(x), sum(pair[1], pair[2]), prod(pair[1], pair[2]))))
  m <- rbind(x, x)
  print(kind(c(rowSums(m), rowMeans(m), colSums(t(m)), colMeans(t(m)))))
  print(kind(c(cumsum(x), max(x), min(x))))
}
print(kind(sum(c(Inf, -Inf, NA))))
print(kind(sum(NaN, NA)))
small <- c(1e-3, 1e-5, 3e-9, 1e-12, 1e-300)
small <- c(small, -small)
for (f in list(sin, cos, tan, asin, acos, atan, sinh, cosh, tanh, asinh, atanh, exp, expm1, log1p)) print(sprintf("%a", f(small)))
print(sprintf("%a", acosh(1 + small[1:4])))
