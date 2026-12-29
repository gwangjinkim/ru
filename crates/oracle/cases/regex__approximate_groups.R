# TRE's approximate matcher over the tagged automaton: which of the equally cheap matches wins, and
# where its groups are.
set.seed(7)
texts <- c("1 lazy", "abc", "aabbcc", "xyz", "ab ab c", "abab-12", "", "lay sy", "a1", "-1", "éb",
           replicate(10, paste(sample(c("a", "b", "c", "z", "-", "1", " "), sample(1:9, 1), TRUE),
                               collapse = "")))
patterns <- c("(lay)(sy)", "(ab|a)(bc|c)?", "(a|b)*c", "((a)b)(c)", "^(ab)(c)$", "(x*)(y*)z",
              "([[:alpha:]]+)-([[:digit:]]+)", "[[:alpha:]]-[0-9]", "[^[:alpha:]]-", "a.c")
bounds <- list(1, 2, 0.3, list(all = 3, insertions = 1), list(cost = 2, deletions = 0))
show <- function(z) paste0("[", paste(z, attr(z, "match.length"), sep = ":", collapse = ","), "]")
for (p in patterns) for (bound in bounds) {
    found <- aregexec(p, texts, max.distance = bound)
    cat(p, vapply(found, show, ""), "\n")
    # agrep compiles the pattern without groups, so ties between paths fall another way.
    cat(agrep(p, texts, max.distance = bound, fixed = FALSE), "|",
        agrep(p, texts, max.distance = bound, fixed = FALSE, ignore.case = TRUE), "\n")
}
for (p in patterns) {
    d <- adist(p, texts, partial = TRUE, fixed = FALSE, counts = TRUE, costs = c(1, 2, 3))
    cat(p, d, attr(d, "counts"), attr(d, "offsets"), "\n")
}
