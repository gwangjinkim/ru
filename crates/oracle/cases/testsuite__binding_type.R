# From GNU R's own test scripts: binding type.
f <- function(x) .Internal(getBindingType(quote(x), environment()))
f(1)
f()
