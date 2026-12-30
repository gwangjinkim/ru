# Widths and precisions far beyond what a number needs, given directly and through `*`.
t <- function(e) print(tryCatch({ x <- e; c(nchar(x), substr(x, 1, 8)) }, error = conditionMessage, warning = conditionMessage))
t(sprintf("%.7000f", 1)); t(sprintf("%.8000e", pi)); t(sprintf("%8000.3e", 1)); t(sprintf("%.8000s", "abc"))
t(sprintf("%70000d", 1L)); t(sprintf("%70000s", "a")); t(sprintf("%.70000f", 1)); t(sprintf("%99999999d", 1L))
t(sprintf("%*d", 70000L, 1L)); t(sprintf("%5.*f", 1e10, 1)); t(sprintf("%*d", 1e10, 1L)); t(sprintf("%*d", NA_integer_, 1L))
t(formatC(1, digits = 70000, format = "f")); t(formatC(1, digits = 9999)); t(formatC(1, width = 70000)); t(formatC(1L, width = 70000, flag = "0"))
t(formatC("a", width = 70000)); t(format("a", width = 70000)); t(format(1, width = 70000))
