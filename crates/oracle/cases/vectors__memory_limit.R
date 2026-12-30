# `mem.maxVSize()` limits the memory vectors take together, on every platform.
show <- function(expression) {
  cat(tryCatch({
    force(expression)
    "no error"
  }, error = conditionMessage, warning = function(caught) paste("warning:", conditionMessage(caught))), "\n")
}
invisible(mem.maxVSize(Inf))
print(mem.maxVSize())
print(mem.maxVSize(600))
show(numeric(1e8))
show(numeric(1e12))
show(character(1e12))
show(vector("list", 1e10))
show(rep(1, 1e12))
kept <- numeric(5e7)
show(numeric(5e7))
kept <- NULL
show(numeric(5e7))
for (i in 1:20) kept <- numeric(2e7)
show(kept[1e12] <- 1)
show(mem.maxVSize(1))
print(mem.maxVSize(-1))
print(mem.maxVSize(1000.3), digits = 15)
print(colnames(gc()))
failing <- function() numeric(1e10)
cat(try(failing(), silent = TRUE))
print(mem.maxVSize(Inf))
