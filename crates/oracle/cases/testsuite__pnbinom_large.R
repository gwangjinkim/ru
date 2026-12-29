# From GNU R's own test scripts: pnbinom large.
options(warn=1)
L <- 1e308
pnbinom(L, L, mu = .7)
pnbinom(1e10, 1e10, mu=5)
dnbinom(1e10,1e10,mu=5)
