# Seeking in text files, UTF-16 and delimiters.
cat("-- seek\n")
f <- tempfile(); cat("1 2 3 4\n5 6\n", file = f); fd <- file(f, open = "rt"); scan(fd, double(), n = 2, quiet = TRUE); seek(fd, 0, "start"); readLines(fd, 1); seek(fd); close(fd)
cat("-- utf16\n")
r <- as.raw(c(0xff, 0xfe, 0x48, 0, 0x65, 0, 0, 0xd8, 0x6c, 0, 0x6f, 0)); iconv(list(r), "UTF-16", "UTF-8", sub = "byte"); iconv(list(r), "UTF-16", "UTF-8"); iconv(list(r[-(1:2)]), "UTF-16LE", "UTF-8", sub = "Unicode"); iconv(list(as.raw(c(0,0x48,0xd8,0,0,0x49))), "UTF-16BE", "UTF-8", sub = "?"); iconv(list(as.raw(c(0,0x48,0,0,0,0x49))), "UTF-16BE", "UTF-8", sub = "?")
cat("-- delim\n")
x <- c("a{bc}d", "{a\xe7b}"); try(tools::delimMatch(x)); tools::delimMatch(c("a{bc}d", "é{x{y}}z"))
cat("-- pkgver\n")
r <- tryCatch(iconv("a", "FTU-8", "ASCII//TRANSLIT"), error = conditionMessage); r
