# oracle: library-dependent
# Both ways to start the Kalman filter, and the smoother, to the last bit.
b <- function(...) cat(sprintf("%a", c(...)), "\n")
for (method in c("Gardner1980", "Rossignol2011")) {
  for (model in list(list(.5, 0), list(numeric(), .4), list(c(.5, -.3), c(.2, .1, .4)),
                     list(c(rep(0, 11), .6), .3), list(.999, c(.3, .2)), list(numeric(), rep(.1, 13)))) {
    cat(method, length(model[[1]]), length(model[[2]]), "\n")
    b(makeARIMA(model[[1]], model[[2]], numeric(), SSinit = method)$Pn)
  }
  fit <- arima(lh, order = c(3, 0, 1), SSinit = method, method = "ML")
  b(fit$coef, fit$loglik, fit$sigma2)
}
fit <- StructTS(log10(UKgas), type = "BSM")
b(fit$coef); b(tsSmooth(fit)[1:8, ])
gaps <- presidents; fit <- StructTS(gaps, type = "level"); b(tsSmooth(fit)[1:30])
