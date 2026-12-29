# Printing NA in lists and deparse controls.
cat("-- naprint\n")
m22 <- matrix(list(NA_complex_, 3, "A string", NA_complex_), 2, 2); print(m22, na.print = "<missing value>"); print(m22); print(list(NA, 1), na.print = "-"); print(matrix(list(NA, NULL, NA_character_, 1:3), 2), na.print = "--")
cat("-- dputctl\n")
x <- list(a = NA, b = NA_integer_, c = NA_real_, d = NA_complex_, e = 1, f = 1:1, g = 1:3, h = c(NA, 1:3), i = as.character(NA), j = c("foo", NA, "bar"), k = c(1.5, NA), l = 2, m = 5L, n = c(1, 2)); for (cc in list(NULL, "keepInteger", "keepNA", c("keepInteger", "keepNA"), "all", c("all", "S_compatible"), "S_compatible", c("keepInteger", "S_compatible"), "exact", "digits17", "hexNumeric", c("keepInteger", "keepNA", "showAttributes", "niceNames"), "niceNames", "delayPromises", "useSource", "warnIncomplete", "quoteExpressions")) { cat(cc, ":\n"); dput(x, control = cc) }
