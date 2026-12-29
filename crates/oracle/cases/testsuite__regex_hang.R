# From GNU R's own test scripts: regex hang.
x <- "abcdef"
st <- function(e) invisible(e)
inf <- "[[:alnum:]]+"
gsub("(\\w)(\\w*)", "\\U\\1\\L\\2", "a test of capitalizing", perl=TRUE)
