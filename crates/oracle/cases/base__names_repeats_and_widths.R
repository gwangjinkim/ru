# Names, repeats and widths.
cat("-- nanames\n")
L <- list(1, 2); names(L) <- c(NA, "b"); L3 <- c(L, list(row.names = 2)); names(as.data.frame.list(L3)); names(as.data.frame.list(L3, check.names = FALSE)); x <- list(1); names(x) <- NA; names(as.data.frame(x, check.names = FALSE)); f <- function(...) names(list(...)); do.call(f, x); names(do.call(cbind, x)); names(do.call(data.frame, c(x, list(check.names = FALSE)))); cl <- as.call(c(quote(f), x)); names(cl); is.na(names(cl))
cat("-- tnames\n")
a1 <- structure(1:3, dim = 3L, dimnames = list(n = c("a", "b", "c"))); t(a1); str(dimnames(t(a1))); a1 %*% t(a1); str(dimnames(crossprod(t(a1)))); str(dimnames(a1 %*% t(a1))); str(dimnames(t(a1) %*% a1)); str(dimnames(outer(a1, a1))); str(dimnames(tcrossprod(a1)))
cat("-- mapply\n")
try(mapply(rep, times = 1:4, MoreArgs = 42)); try(mapply(rep, 1:2, 1:2, MoreArgs = 1))
cat("-- replimits\n")
for (e in expression(rep(1:2, times = 4503599627370496), rep(1:2^30, each = 2^31 + 2), rep(1:(2^31 + 1), each = 2^31 + 2), rep(1:3, times = 1:3, each = 0), rep(1:3, times = 1:3, each = 2), rep(1, times = -1), rep(1, times = NA), rep(1:3, times = 1:4), rep(1:3, each = -1), rep(1:3, each = NA), rep(1:3, length.out = -1), rep(1:3, length.out = NA), rep(1:3, times = c(1, NA, 2)), rep_len(1:3, -1), rep.int(1:3, -1), rep.int(1:3, 1:2), rep.int(1:3, 1e16))) print(tryCatch(eval(e), error = conditionMessage))
cat("-- widths\n")
try(formatC("a", width = 2^31)); try(sprintf("%9999d", 1L)); try(format("a", width = 2^31)); try(formatC(1, width = -1e10)); try(format(1, width = "a")); try(format("a", width = -1))
cat("-- sprintf\n")
for (e in expression(sprintf("%8192d", 1L), sprintf("%8193d", 1L), sprintf("%9999d", 1L), sprintf("%9999s", "a"), sprintf("%*d", 9999L, 1L), sprintf("%.9000f", pi), sprintf("%9000.3f", pi), sprintf("%9000d", NA), sprintf("%9000f", Inf), sprintf("%.9000e", 1), sprintf("%8300g", NA_real_), sprintf("%.9000d", 1L), sprintf("%f", 1e300), sprintf("%.8192s", "abc"), sprintf("%*s", 9999L, "a"))) print(tryCatch(nchar(eval(e)), error = conditionMessage))
cat("-- langne\n")
quote(c(1.23456789012346)) != quote(c(1.234567890123456)); quote(c(1)) != quote(c(1L)); quote(x + 1) == quote(x + 1); quote(a) == "a"; quote(f(0.1 + 0.2)) == "f(0.1 + 0.2)"
cat("-- alleq\n")
all.equal(1, 1 + 3e-15, tolerance = 0); all.equal(1, 1 + 3e-15, tolerance = 1e-16)
cat("-- deferred\n")
n <- 1:3e9; length(n); k <- as.character(1:200); length(serialize(k, NULL)); op <- options(OutDec = ","); k <- as.character(c(1.5, 2)); r <- serialize(k, NULL); options(op); length(r); unserialize(r); k
