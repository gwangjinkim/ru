# From GNU R's own test scripts: print na matrix.
m <- matrix(c(NA,3,"A string",NA),2)
print(m, na.print="<missing value>")
print(m, na.print="--", quote=FALSE)
print(c(a=NA,b="x"), na.print="--")
print(matrix(c(NA,1),1), na.print="*")
print(table(c(1,NA),useNA="always"), na.print="z")
