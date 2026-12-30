# matching, duplicates, sums and splits of vectors long enough for several cores
set.seed(3); options(digits = 17); n <- 60000L
h <- function(x) { x <- as.double(x); x[is.na(x)] <- -7; sum(x * (seq_along(x) %% 1009 + 1)) }
sp <- function(x, v) { x[sample.int(length(x), 300)] <- rep(v, length.out = 300); x }
V <- list(few = sample.int(50L, n, TRUE), dense = sample.int(n), wide = sample.int(1e9L, n, TRUE), na = sp(sample.int(1e9L, n, TRUE), c(NA, 0L, -1L)), allna = rep(NA_integer_, n), nafew = sp(sample.int(9L, n, TRUE), NA),
  lgl = sp(runif(n) > .5, NA), dbl = rnorm(n), dbls = sp(round(rnorm(n), 1), c(NA, NaN, -0, 0, Inf, -Inf)), dblw = sp(rnorm(n), c(NA, NaN, -0, 0, Inf, -Inf)), sorted = sort(round(runif(n), 3)), big = as.double(sample.int(1e9L, n, TRUE)) * 2^20,
  str = paste0("k", sample.int(1e4L, n, TRUE)), strw = paste0("k", sample.int(1e9L, n, TRUE)), strna = sp(paste0("k", sample.int(20L, n, TRUE)), c(NA, "", "NA")),
  utf = sp(paste0("k", sample.int(1e4L, n, TRUE)), c("\u00e9", "\u65e5\u672c", iconv("\u00e9", "UTF-8", "latin1"))), utfw = sp(paste0("k", sample.int(1e9L, n, TRUE)), c("\u00e9", iconv("\u00e9", "UTF-8", "latin1"))),
  cplx = complex(real = sample.int(9L, n, TRUE), imaginary = 1), raw = as.raw(sample.int(200L, n, TRUE)), fac = factor(sample(letters, n, TRUE)), date = as.Date("2020-01-01") + sample.int(500L, n, TRUE))
for (k in names(V)) { x <- V[[k]]; d <- duplicated(x); e <- duplicated(x, fromLast = TRUE); u <- unique(x); w <- unique(x, fromLast = TRUE)
  cat(k, sum(d), sum(e), h(d), h(e), length(u), h(match(u, x)), h(match(w, x)), anyDuplicated(x), anyDuplicated(x, fromLast = TRUE), "\n")
  t1 <- x[c(5:1, 100:400)]; cat(" ", h(match(x, t1)), h(match(x, rev(x))), h(match(x, t1, nomatch = -3L)), sum(x %in% t1[1:3]), h(match(x, x[1:30000], incomparables = x[3])), h(match(t1, x)), "\n") }
cat(h(match(V$few, V$dbls)), h(match(V$dbls, V$few)), h(match(V$str, V$fac)), h(match(V$few, as.character(1:20))), h(match(V$lgl, V$few)), h(match(V$few, integer())), h(match(-5:5, V$na)), "\n")
for (k in c("few", "wide", "na", "allna", "lgl", "nafew")) { x <- V[[k]]; s <- c(sum(x), sum(x, na.rm = TRUE), mean(x), mean(x, na.rm = TRUE)); print(s); print(typeof(sum(x, na.rm = TRUE))) }
print(sum(rep(.Machine$integer.max, n))); print(sum(rep(-.Machine$integer.max, n))); print(tabulate(c(V$few, NA, 0L, -1L, 60L, .Machine$integer.max), 55)); print(h(tabulate(V$dense, 3e4)))
S <- list(rnorm(n), runif(n), rexp(n) * 1e300, c(rnorm(n), -1e17, 1e17), rep(0.1, n), c(1e308, 1e308, -1e308, runif(n)), V$dblw, V$dbls, rep(-0, n), rcauchy(n) * 2^sample(-200:200, n, TRUE), c(rep(1, n), 2^64, rep(-1, n)), c(runif(n), Inf), c(runif(n), Inf, -Inf), c(1e308, 1e308, -Inf, runif(n)), -runif(n), ldexp <- runif(n) * 2^-1070)
for (x in S) cat(sprintf("%a", c(sum(x), sum(x, na.rm = TRUE), mean(x), sum(rev(x), na.rm = TRUE))), "\n")
print(1 / sum(rep(-0, n)))
for (k in c("few", "lgl", "dbl", "str", "cplx", "raw", "utf", "date")) { x <- V[[k]]; for (g in list(V$fac, factor(V$few), factor(V$nafew), factor(V$dense %% 9000L))) { p <- split(x, g); q <- unlist(lapply(p, length)); cat(k, length(p), h(q), if (k %in% c("few", "lgl", "dbl")) sprintf("%a", h(unlist(p, use.names = FALSE))) else h(match(unlist(p), x)), "\n") } }
p <- split(setNames(V$dbl, V$str), V$fac); print(head(p[[3]])); print(sprintf("%a", tapply(V$dbl, V$fac, sum)[1:5])); print(table(V$nafew, useNA = "always")); print(h(table(V$few, V$nafew))); print(sprintf("%a", rowsum(V$dbl, V$few)[1:5, 1])); print(head(aggregate(V$dbl, list(g = V$few), mean), 3))
print(h(split(1:n, rep(1:7, length.out = n))[[3]])); r <- tryCatch(split(1:n, structure(rep(3L, n), levels = "a", class = "factor")), error = conditionMessage); print(if (is.character(r)) r else "ok")
print(levels(factor(V$dbls))[1:4]); print(h(factor(V$str))); print(h(as.integer(factor(V$utf))))
