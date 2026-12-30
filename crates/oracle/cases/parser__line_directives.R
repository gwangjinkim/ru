# `#line` comments rename the lines after them in source references.
where <- function(srcref) {
  c(srcref, basename(attr(srcref, "srcfile")$filename), class(attr(srcref, "srcfile"))[1])
}
code <- c(
  '#line 11 "/a/b.Rmd"', "f <- function() {", "  g()", "}",
  "#line 30", "x <- 1; y <- 2", '#line 7 "zz.R" trailing', "z <- {", "  a",
  '#line 90 "/a/b.Rmd"', "  b", "}"
)
exprs <- parse(text = code, keep.source = TRUE)
for (srcref in attr(exprs, "srcref")) print(where(srcref))
for (srcref in attr(exprs[[4]][[3]], "srcref")) print(where(srcref))
print(where(attr(exprs[[4]][[3]], "wholeSrcref")))
print(where(attr(exprs, "wholeSrcref")))
eval(exprs[[1]])
print(getSrcFilename(f))
print(getSrcLocation(f))
print(ls(attr(exprs, "srcfile")))
print(getParseData(exprs)[, c("line1", "col1", "line2", "col2", "token", "text")])

# Not directives: an indented comment, one without a number, and text inside a string.
exprs <- parse(text = c(' #line 5 "n.R"', "#line x", 'a <- "', '#line 9 "s"', '"', "b"), keep.source = TRUE)
for (srcref in attr(exprs, "srcref")) print(where(srcref))
