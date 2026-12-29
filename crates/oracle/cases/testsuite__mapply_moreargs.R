# From GNU R's own test scripts: mapply moreargs.
try(mapply(rep, times=1:4, MoreArgs=42))
try(mapply(1, 2))
mapply(function(x,y) x+y, 1:2, MoreArgs=pairlist(y=1))
