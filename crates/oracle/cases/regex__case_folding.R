# TRE lets a character match itself, its upper case and its lower case, not everything Unicode
# folds together: the long s is no "s", and the final sigma is not the other one.
letters <- c("s", "S", "ſ", "k", "K", "\u212a", "ß", "ẞ", "İ", "i", "I", "σ", "ς", "Σ", "å", "Å",
             "\u212b", "µ", "μ", "Μ", "é", "É", "ǆ", "ǅ", "Ǆ", "ÿ", "Ÿ", "θ", "ϑ", "ᾳ", "ᾼ", "1")
show <- function(p) {
    for (q in p) cat(q, letters[grepl(q, letters, ignore.case = TRUE)], "\n")
}
show(letters)
show(paste0("[", letters, "]"))
show(paste0("[^", letters, "]"))
show(c("[a-z]", "[A-Z]", "[^a-z]", "[α-ω]", "[À-ß]", "[r-t]", "[sk]", "[J-L1-9]", "\\w"))
gsub("(s)(k)?", "<\\1\\2>", c("skSK", "ſk", "s\u212a", "ask"), ignore.case = TRUE)
regexpr("s+k", c("xssſk", "SSK"), ignore.case = TRUE)
agrepl("sock", c("SOCK", "ſock", "soc\u212a"), max.distance = 0, ignore.case = TRUE)
grepl("s", c("ſ", "S"), ignore.case = TRUE, perl = TRUE)
