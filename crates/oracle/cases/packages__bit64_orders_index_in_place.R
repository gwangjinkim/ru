# oracle: requires bit64
# bit64 and bit sort an index vector in place through a writable pointer, and reads after that,
# compiled or not, must see what they wrote even though seq_along() made a compact sequence.
suppressMessages({ library(bit64); library(bit) })
y <- as.integer64(c(4, 2, 9, 1, 7))
i <- seq_along(y)
invisible(mergeorder(y, i))
print(i)
print(i[2:3])
print(c(9, 8, 7, 6, 5)[i])
print(as.character(y[i]))
print(sum(i * c(1, 10, 100, 1000, 10000)))
f <- function(y) {
  total <- 0
  for (round in 1:300) {
    i <- seq_along(y)
    quickorder(y, i)
    for (k in i) total <- total * 1.0001 + k
    for (k in 1:5) total <- total + i[k] * k
  }
  total
}
print(f(y))
