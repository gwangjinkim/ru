# A group repeated zero times keeps its number in a pattern with approximate bounds, and is
# reported as the empty string at the start of the match.
show <- function(pattern, text) {
  found <- regexec(pattern, text)[[1]]
  cat(pattern, text, paste0(found, ":", attr(found, "match.length")), gsub(pattern, "<\\1.\\2>", text), "\n")
}
for (pattern in c("(a){0}(b){1+1}", "(b){+1}(a){0}", "((a){0}b){1+1}(c)?", "(a)?(b){+1}", "(a){0}(b)", "(b){,1+1}(a)"))
  for (text in c("ab", "xb", "ba", "xbc")) show(pattern, text)
