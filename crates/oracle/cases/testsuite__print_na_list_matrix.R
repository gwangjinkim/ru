# From GNU R's own test scripts: print na list matrix.
m <- matrix(list(NA_complex_, 3, "A string", NA_complex_), 2,2)
print(m, na.print="<missing value>")
print(list(NA,1), na.print="--")
print(matrix(list(NA,NULL,1:3,NA_character_),2), na.print="-")
