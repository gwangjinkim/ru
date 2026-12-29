# From GNU R's own test scripts: remove names matched terms.
attr(terms(~x+f(FALSE)+f(0L)+f(0)+f("0")+g(NA)+g(NA_integer_)),"term.labels")
attr(terms(~f(1)+f(1L)+f(1i)),"variables")
deparse(attr(terms(~f(NA)+f(NA_real_)),"variables"))
