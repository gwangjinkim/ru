# The robustness weights take the median of 6 |residuals| from GNU R's own partial sort, which can
# stop before the lower of the two middle values is in place.
h <- function(z) cat(sprintf("%a", unlist(z)), "\n")
for (outer in c(0, 1, 5, 8, 15)) {
    fit <- stl(nottem, "per", robust = TRUE, outer = outer)
    h(fit$time.series[c(1, 50, 240), ])
    h(sum(fit$weights))
}
fit <- stl(log(co2), s.window = 21, robust = TRUE)
h(fit$weights[1:12])
h(colSums(fit$time.series))
h(stl(nottem, "per")$time.series[1:3, ])
