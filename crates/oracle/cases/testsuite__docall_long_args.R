# From GNU R's own test scripts: docall long args.
f <- function() 1
g <- function(...) f(...)
try(do.call(g, mtcars[1:3]))
