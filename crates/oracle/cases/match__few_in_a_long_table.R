# match and %in% of a few elements against a much longer table, which is read once up to the last
# first match: every key kind, repeats, absent keys, both zeros, NA and NaN, and encodings
set.seed(11); n <- 40000L; latin <- iconv("caf\u00e9", "UTF-8", "latin1"); utf8 <- "caf\u00e9"
tables <- list(wide = sample.int(1e9L, n, TRUE), dense = sample.int(n), few = sample.int(3L, n, TRUE), last = c(rep(1L, n), 2L, NA),
  lgl = c(rep(FALSE, n), NA, TRUE), dbl = c(rnorm(n), -0, NaN, NA, Inf), whole = as.double(sample.int(1e9L, n)),
  str = c(paste0("k", sample.int(1e9L, n, TRUE)), NA, "NA", ""), utf = c(paste0("k", sample.int(1e9L, n, TRUE)), latin, "last"),
  cplx = complex(real = sample.int(9L, n, TRUE), imaginary = 1), raw = as.raw(sample.int(200L, n, TRUE)))
for (name in names(tables)) { table <- tables[[name]]; m <- length(table)
  for (x in list(table[m], table[c(m, 5L, m, 1L)], table[c(m - 0:3, 7:60, 7:9)], rev(table)[1:2500])) {
    p <- match(x, table); stopifnot(identical(p, match(x, table, nomatch = NA_integer_)), identical(x %in% table, p > 0L))
    cat(name, length(x), sum(p), head(p, 5), "\n") } }
print(match(c(2L, NA, 7L, 2L), tables$last)); print(match(c(TRUE, NA, FALSE), tables$lgl)); print(match(c(TRUE, NA), tables$lgl[1:n]))
print(match(c(0, NaN, NA, -Inf, Inf), tables$dbl) - n); print(match(c("NA", NA, "", "absent"), tables$str) - n)
print(match(c(utf8, latin, "last", utf8), tables$utf) - n); print(match("last", tables$utf) - n); print(match(utf8, tables$str))
print(match(c(5, 2.5, 2), tables$last)); print(match(c("2", "x"), tables$last)); print(match(5L, tables$last, nomatch = -4L))
print(match(c(2L, NA), tables$last, incomparables = NA)); print(c(9L, 2L) %in% tables$last)
print(match(factor(c("b", "z", "b")), c(rep("a", n), "b")) - n); print(match("b", factor(c(rep("a", n), "b"))) - n)
print(match(as.Date("2020-02-01"), as.Date("2020-01-01") + 0:999)); print(match(integer(), 1:100)); print(match(c(3L, 99L, 101L), 1:100))
print(match(c(1L, 2L), c(rep(1L, 14), 2L))); print(match(1L, c(rep(3L, 15), 1L))); print(setdiff(c(4L, 1e6L), tables$dense)); print(intersect(c(4L, 1e6L), tables$dense))
