# From GNU R's own test scripts: subset2 missing name.
x <- list(a=1:3, b=2:4)
try(x[[c("c","d")]])
try(list(a=list(b=1))[[c("a","z")]])
try(list(a=list(b=1))[[c(1,5)]])
