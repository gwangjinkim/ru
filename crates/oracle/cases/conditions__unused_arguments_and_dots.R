# The arguments an "unused argument" error names, and a `...` that an assignment replaced.
f <- function(a) 1
t <- function(e) cat(tryCatch(e, error=conditionMessage), "\n")
t(f(1,2)); t(f(1,)); t(f(1,2,)); t(f(1,,3)); t(f(1,b=x+y,`a b`=2L)); t(f(1,"s",function(x) {x
1})); t(f(1, NULL)); t(f(1, 1:3)); t(f(1, if (a) b else c, {2})); t(c(1,2,recursive=TRUE,use.names=1,1)); t(do.call(f, list(1, 1:3, 2L, as.name("q"), list(a=1L)))); t(f(1, `NA`=3)); t(f(1,x=)); t(do.call(f, c(1,as.list(1:300)))); t(rep_len(1,2,3)); t(f(1, "a b"="q"))
t <- function(e) print(tryCatch(e, error=conditionMessage))
f <- function(...) { "..." <- 1; ...elt(1) }; t(f(1)); f <- function(...) { "..." <- 1:2; ...length() }; t(f(1)); f <- function(...) { "..." <- NULL; ...names() }; t(f(1)); f <- function(...) { "..." <- 1; list(...) }; t(f(1)); f <- function(...) { "..." <- 1; ..1 }; t(f(1)); f <- function(...) { "..." <- NULL; ...elt(1) }; t(f(1)); f <- function(...) { "..." <- NULL; ...length() }; t(f(1)); f <- function(...) { "..." <- NULL; nargs() }; t(f(1))
g <- function() options(warn = 1); t(do.call(g, mtcars))
for (e in expression(rep(1, times = 4503599627370496, each = 2),  rep(1:(2^31 + 1), times = 1:(2^31 + 3), each = 2^31 + 2), rep(1:(2^31 + 1), times = 1:(2^31 + 3)))) print(tryCatch(eval(e), error=conditionMessage))
