# From GNU R's own test scripts: default arg arith.
f <- function(y = {x[] <- 1; 0}) { x <- numeric(1); x + y }
f()
f()
f <- function(y = {x[[1]] <- 5; 0}) { x <- numeric(1); x + y }
f()
f()
