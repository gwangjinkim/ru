# From GNU R's own test scripts: norm na.
m <- matrix(c(NA,1,2,3),2)
sapply(c("O","I","F","M","2"), function(t) norm(m,t))
m[1] <- NaN
sapply(c("O","I","F","M","2"), function(t) norm(m,t))
norm(matrix(c(3,4)),"F")
norm(matrix(c(3+0i,4i)),"F")
