# A default argument that assigns a local variable is evaluated after the operand to its left.
f <- function(x, y = {x <- 10; 1}) x * (1 + y)
for (i in 1:4) print(f(1))
g <- function(y = {x[] <- 1; 0}) { x <- numeric(1); x + y }
for (i in 1:4) print(g())
s <- 0
for (i in 1:5000) s <- s + f(1)
s
