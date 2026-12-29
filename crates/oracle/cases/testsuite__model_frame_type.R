# From GNU R's own test scripts: model frame type.
try(model.frame(mpg ~ wt, data=list(mpg=mtcars, wt=1:2)))
mpg <- list(1)
wt <- 1:2
try(model.frame(mpg~wt))
try(model.frame(count~1))
