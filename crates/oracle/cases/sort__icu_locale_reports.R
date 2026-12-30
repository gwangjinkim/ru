# icuGetCollate() names the locale whose rules the collator follows and the nearest one ICU knows.
# After Sys.setlocale() there is no collator until the first comparison, and nothing to set.
report <- function() cat(icuGetCollate(), "|", icuGetCollate("valid"), "\n")
report()
set <- function(locale) { cat(Sys.setlocale("LC_COLLATE", locale), "\n"); report() }
set("C.UTF-8"); print(sort(c("B", "a"))); report()
set("C.UTF-8"); icuSetCollate(strength = "primary "); report(); print(sort(c("A", "a")))
set("C"); print(sort(c("B", "a"))); report()
names <- c("de", "de_DE", "de_AT", "sv", "en_US", "en_GB", "root", "de@collation=phonebook", "zh_TW",
           "zh_CN", "POSIX", "fr", "fr_CA", "no", "nb_NO", "nn_NO", "es_ES", "tlh", "sr_RS", "iw",
           "ASCII", "none", "default")
for (name in names) { icuSetCollate(locale = name); cat(name, ""); report() }
tryCatch(.Internal(icuGetCollate(3L)), error = conditionMessage)
