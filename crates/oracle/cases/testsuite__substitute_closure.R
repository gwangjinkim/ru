# From GNU R's own test scripts: substitute closure.
substitute(f(x), list(f = function(x) x + 1))
substitute(f(x), list(f = quote(function(x) x + 1)))
deparse(as.call(list(function(x, y=2) {x+y}, 1)))
