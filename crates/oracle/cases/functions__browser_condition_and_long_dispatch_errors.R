# `browser()` that its condition turns off, and the classes a dispatch error has room for.
typeof(browser)
browser(expr = FALSE)
f <- function(x) UseMethod("f")
for (n in c(11, 57, 100, 500)) print(tryCatch(f(structure(1, class = paste0(strrep("a", n), 1:40))), error = conditionMessage))
tools::delimMatch(c("a{b{c}d}e", "\\{x{y}", "%{a}\n{b}", "none", NA))
tools::delimMatch("a|b|c", c("|", "|"))
try(tools::delimMatch("{a\xe7}"))
s <- "fa\xE7ile"
Encoding(s) <- "latin1"
r <- .C(tools:::C_Renctest, s)[[1]]
Encoding(r)
