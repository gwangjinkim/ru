# From GNU R's own test scripts: active binding subassign.
y <- 1 + 0
makeActiveBinding("x", function(v) y, .GlobalEnv)
x[1] <- 2
y
f <- function() { z <- c(1,2,3); makeActiveBinding("w", function(v) z, environment()); w[2] <- 9; z }
f()
f()
