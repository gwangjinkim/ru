# Back-references run on TRE's own backtracking matcher, which gives up when a path that read the
# whole text fails last: `(.+)\\1` finds nothing in "foo". Bad ranges, doubled repetition operators
# and escaped letters under `ignore.case` follow TRE's parser.
pats <- c("(.+)\\1","(a)\\1","(a*)\\1","(a|b)\\1","(.)(.)\\2\\1","(ab?)\\1","^(.*)\\1$","(a)?\\1b","(a*)(b*)\\2\\1","((a)|b)\\2","\\b(\\w+) \\1\\b","(a*?)\\1","(a)(b)?\\2","([[:alpha:]])\\1","([a-c]+)x\\1","(.)\\1+","(.)\\1*","((.)\\2)+","(a\\1)","(a)\\2","\\1(a)","(a){2}\\1","(a|ab)(c|bcd)\\1","(.*)\\1","()\\1","(^a|b)\\1","(a)\\1|b","x*(y)\\1","(\\w)\\1$","(a+)(b)\\1","(\u00e9)\\1","(.)\u00e9\\1","(.)\\1{2}","(.)(\\1)","(.)\\1\\1","\\<(.)\\1","(.)\\1\\>","(.)\\1\\b","(.)\\1\\B","(.)\\1$","(a)\\1?","(a)(\\1)*b","(?i)(a)\\1","(?:a(b))\\1",
 "[z-a]","[b-a]x","[a-c-e]","[a-[:digit:]]","[+-[:digit:]]","[[-a]","[a-]","[-a]","[--a]","[a-c-]","[^-a]","[^z-a]","[a-","[a-c-","[[:alpha:]-z]","[[:alpha:]-]","[]-a]","[+--]","[[.a.]]","[[=a=]]","[[.a","[[:alpha","[a[:digit:]-z]","[%--]","[!--/]",
 "a**","a*+","a+*","a?*","a??*","a??","a*?*","(a*)*","a{2}*","a{2}+","a{2}?","a{2}?*","**","^**","(**)","*a","+*","a|**","(a|b)**",
 "\\x41","\\x{41}","\\x41b","(\\x41)\\1","[\\x41]","\\k","\\S\\k","\\y","\\Ka","\\xe9","\\x{e9}","s\\x41k","\\-","\\_a")
txt <- c("", "foo", "aab", "abab", "1010", "a,b,,c", "  pad  ", "abba", "aaaa", "the the cat", "b",
  "ab", "KsA", "z", "5", "+", "\u00c9\u00e9", "bxxab a", "\u00e9y-Sk", "acabxab")
show <- function(x) cat(tryCatch(deparse(x, width.cutoff = 500L),
  error = conditionMessage, warning = conditionMessage), sep = "\n")
for (ignore in c(FALSE, TRUE)) for (p in pats) {
  cat("==", encodeString(p), ignore, "\n")
  show(c(regexpr(p, txt, ignore.case = ignore)))
  show(attr(regexpr(p, txt, ignore.case = ignore), "match.length"))
  show(gsub(p, "<\\1>", txt, ignore.case = ignore))
}
