# From GNU R's own test scripts: remove base.
try(remove("ls", envir=baseenv()))
try(remove("ls", envir=asNamespace("base")))
exists("ls")
try(rm("zzz", envir=emptyenv()))
