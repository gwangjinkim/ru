# From GNU R's own test scripts: call compare.
quote(c(1.234567890123456)) != quote(c(1.2345678901234567))
quote(f(1.234567890123456)) == quote(f(1.2345678901234567))
quote(a) == "a"
quote(f(x)) == "f(x)"
