# From GNU R's own test scripts: do call foo.
try(do.call("identity", alist(foo), envir = new.env()))
f <- function() do.call("identity", alist(foo), envir = new.env())
try(f())
try(f())
try(do.call(identity, alist(foo)))
try(identity(foo))
