# Distributions and tests at the edge of their range.
cat("-- rhyper\n")
set.seed(19); t30 <- 2^30; rhyper(3, t30, t30, 18); set.seed(1); rhyper(5, 2^30, 2^29, 1000); rhyper(5, 3e9, 10, 5); rhyper(3, 1e9, 1e9, 1.9e9)
cat("-- pnbinomL\n")
options(warn = 1); L <- 2^(1023 + c(-1/16, 0, 0.5)); pnbinom(L, L, mu = 0.7); pnbinom(L, L, prob = 1/4); pbeta(1/4, L, L); pbeta(1/4, L, L, log.p = TRUE); lbeta(2e306, 8e306); beta(2e306, 8e306)
cat("-- bgrat\n")
invisible(pbeta(1e-311, 1e-15, 21))
cat("-- fisher\n")
reli <- cbind(Si = c(2121, 100, 27, 0), av = c(4700, 216, 67, 0), Nc = c(6234, 2461, 502, 14)); try(fisher.test(reli, workspace = 2e+06))
fisher.test(matrix(c(3,1,2,4,0,5,1,1,2),3))$p.value
cat("-- kmeans\n")
set.seed(1); rr <- c(rep(-0.4, 5), rep(-0.4 - 1.11e-16, 14), -0.5); k <- kmeans(rr, 3, trace = 2); k$iter; k$ifault; k$cluster; set.seed(1); kmeans(c(1, 2, 5, 6, 9), 2, trace = 1)$size
cat("-- ahrens\n")
RNGkind("Mersenne", "Ahrens-Dieter"); set.seed(123); RNGkind(); print(rnorm(4), digits = 15); print(sum(rnorm(50000)), digits = 15); RNGkind("default", "default"); set.seed(1); try(RNGkind("user")); try(RNGkind(normal.kind = "user")); RNGkind(normal.kind = "Buggy Kinderman-Ramage"); set.seed(1); print(rnorm(3), digits = 15); print(sum(rnorm(50000)), digits = 15)
cat("-- rngkinds\n")
for (k in c("Knuth-TAOCP", "Knuth-TAOCP-2002")) { set.seed(123, k); print(RNGkind()); invisible(runif(100)); print(runif(4), digits = 15); set.seed(1000, k); print(rnorm(3), digits = 15); print(length(.Random.seed)); print(sum(.Random.seed)) }; s <- .Random.seed; a <- runif(5); .Random.seed <- s; identical(a, runif(5)); print(runif(2000)[1998:2000], digits = 15)
