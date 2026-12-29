runmed(c(1, 5, 2, 8, 3), 3, print.level = 1)
fit <- with(cars, smooth.spline(speed, dist, df = 10, control.spar = list(trace = TRUE)))
fit$df
