# From GNU R's own test scripts: isSymmetric null.
isSymmetric(matrix(1,  dimnames = list(NULL, NULL)))
isSymmetric(matrix(,0,0, dimnames=list(NULL, NULL)))
