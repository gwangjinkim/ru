# Burg's and Whittle's recursions for several series, to the last bit.
h <- function(z) cat(sprintf("%a", unlist(z)), "\n")
series <- list(ts.union(mdeaths, fdeaths), EuStockMarkets[1:200, ])
for (x in series) for (method in c("yule-walker", "burg")) for (aic in c(TRUE, FALSE)) {
    fit <- ar(x, method = method, aic = aic, order.max = 4)
    cat(method, aic, fit$order, "\n")
    h(fit$ar)
    h(fit$var.pred)
    h(fit$aic)
    h(fit$partialacf)
}
h(ar(series[[1]], method = "burg", order.max = 3, var.method = 2)$var.pred)
ar(ts.union(lh, lag(lh, 1))[2:40, ], method = "burg", order.max = 2)
