# From GNU R's own test scripts: warnings count.
f <- function() for(i in 1:12) warning("w", i)
f()
