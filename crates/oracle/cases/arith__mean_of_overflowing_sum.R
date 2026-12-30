# The mean of numbers whose sum overflows, which GNU R makes again of smaller terms.
set.seed(3); for (n in c(5,60000)) { x <- c(1e308, 1e308, -1e308, runif(n)); cat(sprintf("%a", c(mean(x), mean(c(1e308,1e308,1.5e308,runif(n))), mean(-x), mean(c(rep(1.7e308,n), 3)))), "\n") }
print(mean(c(1e308,1e308,Inf))); print(mean(c(1e308,1e308,NA))); print(mean(c(1e308,1e308,NaN))); print(mean(c(Inf,-Inf)))
