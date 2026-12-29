"""Writes random R programs with small functions that call each other, for comparing engines.

Usage: generate_calls.py SEED COUNT > programs.R
The functions work on vectors, strings, lists and objects with S3 methods. Some of their arguments
print, fail or are never used, so that an engine that evaluates them too early is found out.
"""
import random
import sys

SEED, COUNT = int(sys.argv[1]), int(sys.argv[2])
VALUES = ["1", "2L", "0", "-1.5", "NA", "TRUE", "FALSE", "NULL", '"a"', '"zz"', '""', "NA_character_", "c(1, NA, 3)", "1:4", "c(a = 1, b = 2)", 'c("x", "y", NA)',
          "list(a = 1, b = 'q', cc = 1:3)", "list()", "oa", "ob", "of", "od", "om", "integer()", "c(TRUE, NA)", "2147483647L", "list(1, 'z')", "la", "vv", "ss"]
UNARY = ["length", "sum", "is.null", "names", "is.na", "!", "-", "abs", "sqrt", "as.character", "as.integer", "nchar", "unlist", "rev", "max", "range", "class", "toupper",
         "seq_along", "is.numeric", "is.character", "any", "mean", "unique", "cumsum", "as.numeric", "unclass", "is.function", "dim", "levels", "round", "is.list", "inverse"]
BINARY = ["+", "-", "*", "/", "==", "<", ">=", "&", "|", "&&", "||", "%%", "^", ":", "!=", "%in%"]


class Program:
    def __init__(self, rng):
        self.r = rng

    def expr(self, names, depth=0):
        r, k = self.r, self.r.random()
        if depth > 2 or k < 0.3:
            return r.choice(names) if r.random() < 0.8 else r.choice(VALUES)
        sub = lambda: self.expr(names, depth + 1)
        if k < 0.45:
            return f"({sub()} {r.choice(BINARY)} {sub()})"
        if k < 0.6:
            return f"{r.choice(UNARY)}({sub()})"
        if k < 0.68:
            return f"{r.choice(names)}{r.choice(['$a', '$b', '$c', '[[1]]', '[1]', '[2]', '[-1]', '[[2]]', '[NA]', '[0]'])}"
        if k < 0.76:
            return f"{r.choice(['c', 'list', 'paste0', 'paste', 'c'])}({r.choice(['', 'a = ', 'k = '])}{sub()}, {sub()})"
        if k < 0.82:
            return f"if ({sub()}) {sub()} else {sub()}"
        if k < 0.86:
            return r.choice(["missing(y)", "substitute(x)", "nargs()", "length(sys.call())", "match.arg(z, c('aa', 'bb'))", "environment()$x"])
        if k < 0.97:
            return self.call(names, depth)
        return r.choice(['stop("no")', '{ warning("hm"); 1 }', '{ cat("c "); 2 }'])

    def call(self, names, depth=0):
        r = self.r
        # Each function calls only those after it, so that every program ends.
        if not self.callable: return r.choice(names)
        f = r.choice(self.callable)
        args = [self.argument(names, depth) for _ in range(r.choice([1, 1, 2, 2, 3]))]
        if r.random() < 0.25:
            at = r.randrange(len(args))
            args[at] = r.choice(["x = ", "y = ", "z = ", "n = ", "w = "]) + args[at]
        return f"{f}({', '.join(args)})"

    def argument(self, names, depth):
        r = self.r
        return r.choice(['{ cat("p "); 3 }', 'stop("late")', "undefined"]) if r.random() < 0.06 else self.expr(names, depth + 1)

    def body(self, names):
        r = self.r
        lines = []
        for _ in range(r.randint(0, 3)):
            k = r.random()
            if k < 0.4:
                lines.append(f"{r.choice(['t', 'x', 'u'])} <- {self.expr(names)}")
            elif k < 0.65:
                lines.append(f"{r.choice(names)}{r.choice(['$a', '$new', '[1]', '[[1]]', '[2]', '[[2]]', '[5]', '[-1]'])} <- {self.expr(names)}")
            elif k < 0.8:
                lines.append(f"if ({self.expr(names)}) return({self.expr(names)})")
            elif k < 0.9:
                lines.append(f"if ({self.expr(names)}) t <- {self.expr(names)}")
            else:
                lines.append(self.expr(names))
        lines.append(self.expr(names))
        return "{ " + "; ".join(lines) + " }"

    def function(self, extra=""):
        r = self.r
        names = ["x", "x", "y"]
        formals = ["x", "y" if r.random() < 0.5 else f"y = {r.choice(['2', 'x', 'length(x)', 'NULL', 'stop(1)', 'x + 1'])}"]
        if r.random() < 0.3:
            formals.append("z = " + r.choice(["'aa'", "y", "t", "c('aa', 'bb')"]))
            names.append("z")
        if r.random() < 0.3 or extra:
            formals.insert(r.randint(1, len(formals)), "...")
        return f"function({', '.join(formals)}) {self.body(names)}"

    def text(self, number):
        r = self.r
        lines = [f"run({number}, function() {{"]
        order = ["f1", "f2", "f3", "gen", "gen", "gen2"]
        for at in range(3):
            self.callable = order[at + 1:]
            lines.append(f"  f{at + 1} <- {self.function()}")
        lines += ['  gen <- function(x, ...) UseMethod("gen")', '  gen2 <- function(x, y = 1) { UseMethod("gen2") }']
        for name in ["gen.default", "gen.a", "gen.b", "gen2.default", "gen2.factor", "gen2.a", "length.b", "+.a", "[.b", "$.b", "print.a"]:
            self.callable = ["gen2", "inverse"] if name.startswith("gen.") else []
            if name in ("gen.default", "gen2.default") or r.random() < 0.35:
                lines.append(f"  `{name}` <- {self.function('...')}")
        self.callable = order
        names = ["oa", "ob", "la", "vv", "ss", "k"]
        lines += ["  out <- list(); vv <- c(3, 1, 2); ss <- 'str'; la <- list(a = 1, b = 'q', cc = 3L)"]
        for at in range(3):
            lines.append(f"  for (k in {r.choice(['1:4', 'list(1, 2L, NA, vv)', 'list(oa, 1, ob)', 'c(0.5, 2, NA)'])}) out[[length(out) + 1]] <- show({self.call(names)})")
        lines += ["  c(out, list(vv, ss, la, oa, ob))", "})"]
        return "\n".join(lines)


print('''# How GNU R writes a value in a call depends on when it compiled the function, so calls are left out.
oa <- structure(list(a = 3, b = "o"), class = "a"); ob <- structure(list(a = 4, 5), class = c("b", "a")); of <- factor(c("u", "v", "u"))
od <- as.Date("2024-02-03"); om <- matrix(1:4, 2, dimnames = list(NULL, c("a", "b"))); la <- list(a = 9, 2); vv <- 1:3; ss <- "s"
inverse <- function(x) 1 / x
first <- function(call) if (is.call(call)) deparse(call[[1]])[1] else "none"
show <- function(e) {
  notes <- character()
  value <- withCallingHandlers(tryCatch(withVisible(e), error = function(e) paste("error:", conditionMessage(e), first(conditionCall(e)))),
    warning = function(w) { notes <<- c(notes, paste(conditionMessage(w), first(conditionCall(w)))); invokeRestart("muffleWarning") })
  list(value, notes)
}
run <- function(number, f) {
  cat("#", number, "\\n")
  value <- tryCatch(f(), error = function(e) paste("outer error:", conditionMessage(e)))
  cat(gsub("NaN", "NA", deparse(value, control = c("keepNA", "keepInteger", "niceNames", "showAttributes", "digits17"))), sep = "\\n")
}''')
for number in range(COUNT):
    print(Program(random.Random(SEED * 1_000_003 + number)).text(number))
