# From GNU R's own test scripts: pretty large.
sapply(c(1e307,5e307,1e308,1.5e308,1.79e308), function(f) length(pretty(c(-f,f), n=100, min.n=1)))
