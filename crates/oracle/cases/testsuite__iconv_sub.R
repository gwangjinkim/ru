# From GNU R's own test scripts: iconv sub.
z <- "\U1f600"
iconv(z,"UTF-8","ASCII","Unicode")
iconv(z,"UTF-8","ASCII","c99")
iconv("\u00e9","UTF-8","ASCII","c99")
iconv("\u00e9","UTF-8","ASCII","Unicode")
try(iconv("a","FTU-8","ASCII"))
try(iconv("a","FTU-8","ASCII//TRANSLIT"))
r16 <- as.raw(c(0x48,0,0x65,0,0,0xd8,0x6c,0))
iconv(list(r16),"UTF-16LE","UTF-8",sub="byte")
