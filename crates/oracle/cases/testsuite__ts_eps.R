# From GNU R's own test scripts: ts eps.
try(ts(1:711, frequency=2*pi, start=1, end=114, ts.eps=1e-6))
is.ts(ts(1:711, frequency=2*pi, start=1, end=114))
