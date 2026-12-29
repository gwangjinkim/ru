# A default argument that changes the variables of its function.
cat("-- cmpfun\n")
f <- function(y = { x[] <- 1; 0 }) { x <- numeric(1); x + y }; f(); compiler::cmpfun(f)(); g <- function(y = { x <- 9; 0 }) { x <- 1; x + y }; g(); compiler::cmpfun(g)(); h <- function(y = { x[1] <- 5; 0 }) { x <- c(1, 2); c(x + y, x) }; h(); h()
