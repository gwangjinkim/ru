# From GNU R's own test scripts: long deparse c1030.
f <- function(n, x) { d <- deparse(c(strrep("ab ", n), strrep("cd ", 5))); nchar(d) }
f(300)
f(340)
f(345)
f(400)
tryCatch(stop(call. = FALSE, strrep("a",20)), error=conditionMessage)
