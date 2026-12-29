set.seed(1)
rchisq(2, Inf, 1)
try(D(expression(), "x"))
try(deriv(expression(), "x"))
x <- cbind(1, 1:3, 2:4)
r <- suppressWarnings(chol(crossprod(x), pivot = TRUE))
r[3, 3]
attr(r, "rank")
str(xyTable(iris[, 3:4]))
