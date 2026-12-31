# Locale names with a variant or an unknown collation, as ICU resolves them.
for (l in c("de__PHONEBOOK","de_DE_PHONEBOOK","de_AT_PHONEBOOK","es__TRADITIONAL","es_ES_TRADITIONAL","zh__PINYIN","zh__STROKE","zh_TW_STROKE","hi__DIRECT","en_US_POSIX","en_POSIX","de_DE_POSIX","fr__POSIX","en_US_POSIX.UTF-8","de_AT@collation=phonebook","de_AT","de_CH","es@collation=traditional","sv@collation=trad","de@collation=foo","en_US_FOO","sv_SE_FOO","de_DE@euro","sv_SE@euro","de_DE_EURO","C","da__POSIX")) {
 r <- tryCatch({icuSetCollate(locale=l); c(icuGetCollate(), icuGetCollate("valid"))}, error=function(e) conditionMessage(e))
 cat(l, r, sort(c("a","B","_x","A","z","\u00e4","\u00d6","o","ae","af","ad","\u00c4b","llama","lz","ch","cz")), "\n") }
