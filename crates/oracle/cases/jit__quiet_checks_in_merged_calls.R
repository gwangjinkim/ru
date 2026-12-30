# checks merged into their callers keep their results, errors and calls
is_a <- function(x, w) inherits(x, w); ty <- function(x) typeof(x); same <- function(x, y) identical(x, y); vec <- function(x, m) is.vector(x, m)
setClass("P", representation(a = "numeric")); setClass("Q", contains = "P"); s <- new("Q", a = 1); setOldClass(c("kk", "ll")); setClass("R", contains = "ll")
X <- list(1L, 2.5, "a", NULL, quote(b), quote(f(x)), structure(1, class = c("u", "v")), s, globalenv(), sum, ty, 1:3, factor("a"), data.frame(a = 1), list(1), expression(a), new("R", structure(1, class = c("kk", "ll"))))
run <- function(n) { r <- NULL; for (k in 1:n) for (x in X) { a <- ty(x); b <- is_a(x, "v"); d <- same(x, X[[1]]); e <- vec(x, "any"); f <- is_a(x, "P"); if (k == n) r <- c(r, paste(a, b, d, e, f, is_a(x, "ll"), is_a(x, "data.frame"))) }; r }
print(run(3000))
bad <- function(x, w) tryCatch(inherits(x, w), error = function(e) paste(conditionMessage(e), deparse(conditionCall(e))[1]))
loop <- function(n) { for (i in 1:n) r <- is_a(X[[7]], "u"); for (i in 1:n) v <- vec(1, "any"); c(r, v) }
print(loop(20000))
print(try(is_a(1, 2), silent = TRUE)); f <- function(n) { for (i in 1:n) is_a(1, if (i == n) 2 else "a") }
r <- tryCatch(f(15000), error = function(e) print(e)); g <- function(n) for (i in 1:n) vec(1, if (i == n) c("a", "b") else "any")
r <- tryCatch(g(15000), error = function(e) print(e)); h <- function(n) for (i in 1:n) is_a(1, if (i == n) 2 else "a")
r <- withCallingHandlers(tryCatch(h(15000), error = function(e) "caught"), error = function(e) print(sys.call(-1)))
print(r)
for (m in c("a")) { ty <- function(x) class(x); print(ty(1)) }
nameOfClass.gen <- function(x) { calls <<- calls + 1; stopifnot(is.environment(parent.frame())); x$name }
gen <- structure(list(name = "v"), class = "gen"); calls <- 0
of <- function(x, w) inherits(x, w); k <- function(n) { for (i in 1:n) r <- of(X[[7]], "v"); for (i in 1:n) r <- c(r[1], of(X[[7]], gen)); r }
print(k(15000)); print(calls)
mixed <- function(n) { hits <- 0; for (i in 1:n) if (of(X[[7]], if (i %% 5000 == 0) gen else "u")) hits <- hits + 1; hits }
calls <- 0; print(mixed(20000)); print(calls)
