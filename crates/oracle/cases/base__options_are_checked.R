# Options that hold a wrong value.
cat("-- assertopt\n")
try(options(catch.script.errors = NA)); try(options(scipen = NULL)); try(options(list("digits", "width"))); options(catch.script.errors = TRUE)$catch
cat("-- lglwarn\n")
options(warn = 1); f <- function() options(warn = 1 + .Machine$integer.max); try(f())
cat("-- scipen\n")
try(options(scipen = NULL)); try(options(digits = NULL)); try(options(width = NULL)); try(options(expressions = NULL)); try(options(OutDec = NULL)); try(options(warn = NULL)); try(options(max.print = NULL)); try(options(keep.source = NULL)); try(options(echo = NULL)); try(options(browserNLdisabled = NULL))
cat("-- cutoff\n")
form <- reallylongnamey ~ reallylongnamex0 + reallylongnamex1 + reallylongnamex2 + reallylongnamex3; form; op <- options(deparse.cutoff = 80); form; options(deparse.cutoff = 50); form; f <- function(x) { reallylongnamey + reallylongnamex0 + reallylongnamex1 + reallylongnamex2 + reallylongnamex3 }; options(keep.source = FALSE); body(f); quote(reallylongnamey + reallylongnamex0 + reallylongnamex1 + reallylongnamex2 + reallylongnamex3)
cat("-- outdec\n")
op <- options(scipen = -5, OutDec = ","); xx <- as.character(123.456); yy <- paste(1.5); zz <- format(1.5); options(op); xx; yy; zz
