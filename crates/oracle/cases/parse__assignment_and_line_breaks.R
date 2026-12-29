r <- function(s) tryCatch({ parse(text = s); "accepted" }, error = function(e) "syntax error")
for (s in c("f((a = 1))", "if (a = 1) 2", "while (a = 1) 2", "1 + a = 2", "f(a = b = 2)",
            "x[[a = b = 1]]", "f()::g", "(a)::b", "(if (TRUE) 1\nelse 2)", "(if (TRUE) 1\n)",
            "{if (TRUE) 1\nelse 2}", "a = b = 2", "`a`::`b`", "'a'::b")) cat(s, "=>", r(s), "\n")
f <- function(x) stop(if (x) "a" else "b")
body(f)
deparse(quote(x[a, ]))
fn <- function(x) x + 1
is.null(getParseData(fn))
nrow(getParseData(parse(text = "x+1", keep.source = TRUE)))
