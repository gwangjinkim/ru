# From GNU R's own test scripts: beta underflow.
B <- 2^1000
options(warn=1)
beta(B, 4*B)
lbeta(B, 4*B)
