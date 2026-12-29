# From GNU R's own test scripts: norm f na.
(m <- cbind(0, c(NA, 0), 0:-1))
for(ty in c("O","I","F","M","2")) print(is.na(norm(m,ty)))
norm(matrix(c(1,NaN,2,3),2),"F")
norm(matrix(c(1,Inf,2,3),2),"F")
