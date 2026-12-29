# From GNU R's own test scripts: outdec format.
op <- options(OutDec=",")
xx <- format(123.456, scientific=TRUE)
xx
formatC(123.456, format="e")
print(1.5)
paste(1.5)
sprintf("%.2f",1.5)
summary(c(1.5,2))
as.character(1.5)
prettyNum(123.456)
options(op)
xx <- formatC(123.456, mode="double", format="e", digits=5, decimal.mark=",")
xx
