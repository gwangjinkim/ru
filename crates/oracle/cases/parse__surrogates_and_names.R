# Two escapes that name a surrogate pair are one character, and half a pair stays, with a warning.
show <- function(text) {
    cat(text, "")
    withCallingHandlers(
        tryCatch(print(charToRaw(as.character(parse(text = text)[[1]]))),
                 error = function(e) cat("error:", conditionMessage(e), "\n")),
        warning = function(w) {
            cat("warning:", conditionMessage(w), "\n")
            invokeRestart("muffleWarning")
        }
    )
}
for (text in c("'\\ud800'", "'\\udfff'", "'\\ud800\\udc00'", "'\\U0000d800'", "'a\\ud83d\\ude00b'",
               "'\\ud83dx\\ude00'", "'\\ud83d\\ud83d\\ude00'", "`\\ud800`", "`\\u00e9`", "`\\U1F600`",
               "'\\u{d800}'")) show(text)
# A raw string is a name wherever a string is one.
x <- list(a = 1)
x$r"(a)"
f <- function(...) ...names()
f(r"(b c)" = 1)
quote(x$r"(d e)")
