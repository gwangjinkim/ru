f1 <- function(x, y) x; f2 <- function(a, b) { b; a; 1 }; f3 <- function(x, y) missing(y); f4 <- function(x) deparse(substitute(x))
f5 <- function(x, n = length(x)) { x <- x[x > 0]; n }; f6 <- function(x, d = stop("no default")) x
f7 <- function(x) { x$a <- 5; x }; f8 <- function(x) { x[2] <- 9; sum(x) }; f9 <- function(x) { y <- x; y[[1]] <- 0; x[[1]] + y[[1]] }
g <- function(s, ...) UseMethod("g"); g.default <- function(s, ...) "def"; g.a <- function(s, k = 2, ...) s$v * k; g.b <- function(s, ...) stop("b!")
h <- function(x) if (x > 2) "big"; p <- function(...) paste0("<", ..., ">"); q <- function(f, x) f(x) + 1; w <- function(x) as.integer(x)
inv <- function(x) y <- x; k <- function(x) { if (x) return(1); 2 }
a <- structure(list(v = 3), class = "a"); b <- structure(list(v = 3), class = "b"); l <- list(a = 1, b = "z"); v <- c(1, -2, 3)
for (i in 1:4) {
  print(f1(5, stop("no"))); f2(cat("a "), cat("b\n")); print(f3(1)); print(f3(1, 2)); print(f4(a + b)); print(f5(v)); print(f6(3))
  print(f7(l)); print(l); print(f8(v)); print(v); print(f9(v)); print(g(a)); print(g(a, 5)); print(g(1)); print(tryCatch(g(b), error = conditionCall))
  h(3); h(1); print(p("x", i)); print(q(sqrt, 4)); print(q(function(z) z * 2, 4)); inv(3); print(k(TRUE)); print(k(FALSE))
  print(tryCatch(w("u"), warning = function(e) list(conditionMessage(e), conditionCall(e)))); print(tryCatch(f1(), error = function(e) conditionMessage(e)))
  print(tryCatch(f1(1, 2, 3), error = function(e) conditionMessage(e))); print(tryCatch(h(NA), error = function(e) conditionMessage(e)))
}
r <- function(x) length(x) + 1; for (i in 1:3) print(r(1:4)); length <- function(x) 100; for (i in 1:3) print(r(1:4)); rm(length); for (i in 1:3) print(r(1:4))
g.a <- function(s, ...) "new"; print(g(a)); `+` <- function(a, b) 7; print(r(1)); rm(`+`); print(r(1))
mk <- function(o) { list <- o; function(x) list(x) }; u <- mk(function(z) "mine"); for (i in 1:3) print(u(1)); u <- mk(3); for (i in 1:3) print(u(1))
