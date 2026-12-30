# Every branch of the Kinderman-Ramage generators, to the last bit.
for (kind in c("Kinderman-Ramage", "Buggy Kinderman-Ramage")) {
  suppressWarnings(RNGkind("Mersenne-Twister", kind))
  set.seed(1)
  x <- rnorm(20000)
  cat(kind, sprintf("%a", c(range(x), sum(x), sum(x^2), sum(x * seq_along(x)))), "\n")
  cat(sprintf("%a", x[1:60]), sep = "\n")
}
