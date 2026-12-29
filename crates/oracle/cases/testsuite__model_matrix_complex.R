# From GNU R's own test scripts: model matrix complex.
try(model.matrix(~ x, data = data.frame(x=1:3+1i)))
