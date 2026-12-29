# From GNU R's own test scripts: t 1d dimnames.
a <- array(1:3, 3, list(D=letters[1:3]))
str(t(a))
a2 <- array(1:3, 3, list(letters[1:3]))
str(t(a2))
