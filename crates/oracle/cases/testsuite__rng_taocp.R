# From GNU R's own test scripts: rng taocp.
for(k in c("Knuth-TAOCP","Knuth-TAOCP-2002")) { set.seed(123, k); print(RNGkind()); print(runif(4)); set.seed(77, k); print(runif(2)); x <- runif(2500); print(x[2498:2500]); print(length(.Random.seed)); print(sum(.Random.seed)); print(rnorm(2)) }
