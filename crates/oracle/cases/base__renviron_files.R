# The rules of Renviron files: comments, quotes, defaults, and what a bad line does.
f <- tempfile()
writeLines(c("# comment", "RY_A=plain", "RY_B='single quoted'", "RY_C=\"double quoted\"",
             "  RY_D  =  spaces  ", "RY_E=${RY_A}-x", "RY_F=${RY_UNSET-default}",
             "RY_G=${RY_UNSET:-other}", "RY_H=${RY_A:-other}", "RY_I=", "RY_J=${RY_UNSET-${RY_A}}",
             "RY_K=a\\b", "RY_L=a#b", "RY_M=${RY_UNSET-'q r'}", "RY_N=${RY_A", "RY_O=a=b"), f)
readRenviron(f)
for (name in paste0("RY_", LETTERS[1:15])) cat(name, dQuote(Sys.getenv(name, NA), FALSE), "\n")
