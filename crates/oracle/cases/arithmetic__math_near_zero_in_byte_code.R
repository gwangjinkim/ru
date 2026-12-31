# Near zero GNU R 4.6 answers exp, sin and their relatives itself, but its byte code calls the C
# library for a single number. So the last digit depends on whether the code was compiled.
x <- c(-2^-26, 2^-27, -8.5e-9, -1e-10, -0, 1e-4, -2e-17)
show <- function(...) cat(sprintf("%a", c(...)), "\n")
one <- function(v) exp(v)
show(exp(x[1]), exp(-2^-26), exp(x)[1])
for (i in 1:4) show(one(x[1]))
show(vapply(x, one, 0))
show(vapply(x, function(v) exp(v), 0))
show(sapply(x, exp))
show(do.call(exp, list(x[1])), eval(quote(exp(x[1]))))
inner <- function(v) { g <- function(w) exp(w); g(v) }
for (i in 1:4) show(inner(x[1]))
pass <- function(v) v
promised <- function(v) pass(exp(v))
for (i in 1:3) show(promised(x[1]))
loop <- function(n) { s <- 0; for (i in seq_len(n)) s <- s + (exp(x[1]) - 1); s }
show(loop(10), loop(5000))
s <- 0; for (i in 1:3) s <- s + (exp(x[1]) - 1); show(s)
all_of <- function(v) c(acos(v), asin(v), asinh(v), atan(v), atanh(v), cos(v), expm1(v), log1p(v), sin(v), sinh(v), tan(v), tanh(v))
for (i in 1:3) for (v in x) show(all_of(v))
sign_of <- function(v) c(1 / sin(v), 1 / tan(v), 1 / asin(v), 1 / atan(v), 1 / expm1(v), 1 / sinh(v))
for (i in 1:3) print(sign_of(-0))
with_names <- function(v) exp(c(a = v))
for (i in 1:3) show(with_names(x[1]))
in_vector <- function(v) exp(c(v, v))
for (i in 1:3) show(in_vector(x[1]))
in_sum <- function(v) exp(-v * 1 + 0) - 1
for (i in 1:3) show(in_sum(-x[1]))
show(dexp(1e-9), pexp(1e-9), plogis(1e-9), stats::dnorm(1e-9))
