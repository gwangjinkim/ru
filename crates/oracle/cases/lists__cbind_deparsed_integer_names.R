# cbind(deparse.level = 2) names a column with the argument deparsed without options.
x <- 1:2
cbind(a = x, x, x + 1L, c(1L, NA), deparse.level = 2)
rbind(x, x * 2L, "s", deparse.level = 2)
