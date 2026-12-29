environmentIsLocked(baseenv())
try(assign("zzz", 1, envir = baseenv()))
try(rm("pi", envir = baseenv()))
exists("pi")
gcinfo(TRUE)
gcinfo(FALSE)
gctorture(FALSE)
old <- options(check.bounds = TRUE)
x <- 1:3
x[5] <- 1L
x
options(old)
f <- function(x) x + 1
identical(f, compiler::cmpfun(f), ignore.bytecode = FALSE)
isS4(asS4(getClass("MethodDefinition"), FALSE, 2))
names(memory.profile())
all(memory.profile()[c("symbol", "closure", "character")] > 0)
try(list.files(pattern = NA))
f <- function(x, ...) order(stop("a"), x)
try(f(1))
b <- function() NULL
g <- function(x) order(b()$k(x))
try(g(1))
tc <- textConnection("out", "w", local = TRUE)
cat("no newline", file = tc)
isIncomplete(tc)
close(tc)
