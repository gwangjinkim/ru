# qt() takes two or more refinement steps after its expansion, whose last digits show.
p <- c(1e-300, 1e-100, 1e-10, 1e-5, .001, .01, .1, .2, .3, .4, .45, .499, .5, .55, .7, .9, .99, .999)
for (df in c(.5, .9, 1, 1.1, 2, 2.05, 2.5, 3, 4.7, 5, 10, 33, 100, 1e3, 1e6, 1e21)) {
  cat(df, sprintf("%a", suppressWarnings(qt(p, df))), "\n")
  cat(df, sprintf("%a", suppressWarnings(qt(log(p), df, log.p = TRUE, lower.tail = FALSE))), "\n")
}
