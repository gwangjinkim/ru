# From GNU R's own test scripts: t null dimnames.
x <- matrix(1:4,2,dimnames=list(NULL,NULL))
identical(x, t(t(x)))
str(attributes(t(x)))
str(attributes(t(array(3,1,dimnames=list(NULL)))))
