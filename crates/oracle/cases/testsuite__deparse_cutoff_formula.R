# From GNU R's own test scripts: deparse cutoff formula.
form <- reallylongnamey ~ reallylongnamex0 + reallylongnamex1 + reallylongnamex2 + reallylongnamex3
op <- options(deparse.cutoff=80)
form
options(deparse.cutoff=50)
form
quote(aaaaaaaaaaaaaaaaaaaaa+bbbbbbbbbbbbbbbbbbbbbbbbb+ccccccccccccccccccccc+ddddd)
