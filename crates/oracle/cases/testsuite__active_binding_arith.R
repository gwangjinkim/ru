# From GNU R's own test scripts: active binding arith.
f <- function() { x <- numeric(1); y <- 0; rm("y"); makeActiveBinding("y", function() { x[] <<- 1; 0}, environment()); x + y }
f()
f()
compiler::cmpfun(f)()
