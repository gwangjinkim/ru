# From GNU R's own test scripts: parse overflow.
e <- tryCatch(parse(text=strrep("{",60)), error=identity)
class(e)
cat(conditionMessage(e))
e <- tryCatch(parse(text=strrep("(",60)), error=identity)
class(e)
e <- tryCatch(parse(text="x <- (1"),error=identity)
class(e)
