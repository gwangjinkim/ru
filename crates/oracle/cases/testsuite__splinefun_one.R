# From GNU R's own test scripts: splinefun one.
for(m in c("fmm","nat","per")) print(splinefun(1, pi, method=m)(0:2))
print(spline(1, 2, n=3))
