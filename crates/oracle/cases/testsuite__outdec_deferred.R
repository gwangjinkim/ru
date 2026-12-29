# From GNU R's own test scripts: outdec deferred.
op <- options(scipen=-5, OutDec=",")
xx <- as.character(123.456)
options(op)
xx
options(OutDec=",")
as.character(1.5)
paste(1.5, "a")
x <- c(1.5,2)
names(x) <- x
x
