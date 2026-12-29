# Writes `noncentral.tsv`: the noncentral distributions and `ptukey` as GNU R computes them, every
# bit of each value, for `test_noncentral.rs`. Run with GNU R 4.6.2:
#   Rscript noncentral.R > noncentral.tsv
row <- function(.name, .values, ...) {
  arguments <- expand.grid(..., KEEP.OUT.ATTRS = FALSE)
  results <- suppressWarnings(do.call(.values, unname(as.list(arguments))))
  hex <- lapply(arguments, function(x) sprintf("%a", x))
  cat(paste(.name, do.call(paste, hex), sprintf("%a", results), sep = "\t"), sep = "\n")
}
x <- c(0.01, 0.7, 3, 12.5, 90, 260)
df <- c(0.4, 1, 5, 33.3)
ncp <- c(0.3, 7, 79, 81, 300)
p <- c(1e-6, 0.02, 0.5, 0.93, 0.9999)
row("dchisq", function(x, a, b) dchisq(x, a, b), x = x, df = df, ncp = ncp)
for (lower in c(TRUE, FALSE)) for (log in c(FALSE, TRUE)) {
  tag <- paste0(if (lower) "l" else "u", if (log) "l" else "p")
  row(paste0("pchisq.", tag), function(x, a, b) pchisq(x, a, b, lower, log), x = x, df = df, ncp = ncp)
  row(paste0("pbeta.", tag), function(x, a, b, n) pbeta(x, a, b, n, lower, log), x = c(0.001, 0.3, 0.8, 0.999), a = c(0.5, 4), b = c(1, 9), ncp = c(0.3, 7, 81, 300))
  row(paste0("pt.", tag), function(x, a, b) pt(x, a, b, lower, log), x = c(-3, -0.1, 0.5, 2, 30), df = c(1.5, 5, 40), ncp = c(-2, 0.3, 2, 25))
  row(paste0("ptukey.", tag), function(q, n, d) ptukey(q, n, d, lower.tail = lower, log.p = log), q = c(0.3, 1.5, 3.5, 8), n = c(2, 4, 20), df = c(3, 20, 200))
  row(paste0("phyper.", tag), function(x, m, n, k) phyper(x, m, n, k, lower, log), x = c(1, 5, 20), m = c(30, 100), n = c(50, 700), k = c(25, 60))
}
row("dbeta", function(x, a, b, n) dbeta(x, a, b, n), x = c(0, 0.001, 0.3, 0.8, 1), a = c(0.5, 4), b = c(1, 9), ncp = c(0.3, 7, 81, 300))
row("qchisq", function(p, a, b) qchisq(p, a, b), p = p, df = df, ncp = ncp)
row("qbeta", function(p, a, b, n) qbeta(p, a, b, n), p = p, a = c(0.5, 4), b = c(1, 9), ncp = c(0.3, 7, 81))
row("qt", function(p, a, b) qt(p, a, b), p = p, df = c(1.5, 5, 40), ncp = c(-2, 0.3, 2, 25))
