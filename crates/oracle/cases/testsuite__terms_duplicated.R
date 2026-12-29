# From GNU R's own test scripts: terms duplicated.
DF <- data.frame(y=1:4, a=c(1,3,2,5), b=c(2,2,1,0))
names(DF)[3] <- "a"
try(lm(y ~ ., DF))
try(terms(y ~ ., data=DF))
