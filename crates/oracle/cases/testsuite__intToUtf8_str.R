# From GNU R's own test scripts: intToUtf8 str.
x <- rawToChar(as.raw(c(0xc4,0x88,0xa9,2)))
str(x)
print(x)
cat(nchar(x,"bytes"),"\n")
