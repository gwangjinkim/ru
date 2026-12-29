# From GNU R's own test scripts: as data frame list na.
L <- structure(list(1,2), names=c(NA,"row.names"))
names(as.data.frame.list(L, check.names=FALSE))
names(as.data.frame(list(1,2), col.names=c(NA,"b"),check.names=FALSE))
