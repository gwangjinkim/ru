"""Writes random R programs with loops and small functions, for comparing engines.

Usage: generate.py SEED COUNT > programs.R
Run the file with GNU R, with RU_COMPILE=0 (evaluator only) and with RU_COMPILE=1 (compile at once).
The output must be the same. The programs meet NA, NaN, overflow, bad subscripts and type changes.
"""
import random
import sys

SEED, COUNT = int(sys.argv[1]), int(sys.argv[2])
INTS = ["0L", "1L", "2L", "3L", "7L", "-1L", "-5L", "2147483647L", "100000L", "NA_integer_"]
REALS = ["0", "1", "2", "0.5", "-1.5", "3", "1e10", "1e308", "-0.1", "NaN", "Inf", "NA_real_", "2.5"]


class Program:
    def __init__(self, rng):
        self.r = rng
        self.scalars = ["a", "b", "u", "n"]
        self.vectors = ["x", "y", "z", "l"]
        self.loops = []
        self.budget = 26

    def pick(self, items):
        return self.r.choice(items)

    def constant(self):
        if self.r.random() < 0.85:
            return self.pick(["1L", "2L", "3L", "1", "2", "3", "0.5", "0", "0L", "TRUE", "10", "-1"])
        return self.pick(INTS + REALS)

    def index(self, depth):
        if self.loops and self.r.random() < 0.6:
            i = self.pick(self.loops)
            return self.pick([i, i, f"{i} + 1L", f"{i} - 1", f"{i} %% 5L + 1L", f"{i} * 0.7 + 1"])
        return self.pick(["1L", "2", "3", "n", "length(x)", self.expression(depth + 1)])

    def expression(self, depth=0):
        self.budget -= 1
        if depth > 3 or self.budget < 0 or self.r.random() < 0.25:
            return self.pick([self.constant(), self.pick(self.scalars), self.pick(self.scalars + self.loops)])
        k = self.r.random()
        e = lambda: self.expression(depth + 1)
        if k < 0.42:
            return f"({e()} {self.pick(['+', '-', '*', '+', '-', '*', '/', '%%', '%/%', '^'])} {e()})"
        if k < 0.62:
            v = self.pick(self.vectors)
            return f"{v}[{self.index(depth)}]" if self.r.random() < 0.85 else f"m[{self.index(depth)}, {self.index(depth)}]"
        if k < 0.70:
            return f"{self.pick(['abs', 'sqrt', 'floor', 'exp', 'sin', 'ceiling', 'log', '-', '+'])}({e()})"
        if k < 0.78:
            return f"(if ({self.condition(depth + 1)}) {e()} else {e()})"
        if k < 0.88:
            return f"f{self.r.randint(1, 3)}({e()}, {e()})"
        if k < 0.93:
            return f"({self.condition(depth + 1)})"
        return f"length({self.pick(self.vectors)})"

    def condition(self, depth):
        self.budget -= 1
        a, b = self.expression(depth + 1), self.expression(depth + 1)
        c = f"{a} {self.pick(['<', '<=', '>', '>=', '==', '!='])} {b}"
        k = self.r.random()
        if depth < 3 and k < 0.12:
            return f"{c} {self.pick(['&&', '||', '&', '|'])} {self.condition(depth + 1)}"
        if k < 0.17:
            return f"!({c})"
        if k < 0.22:
            return f"is.na({a})"
        return c

    def statement(self, depth, pad):
        self.budget -= 1
        k = self.r.random()
        if k < 0.36 or self.budget < 0:
            return f"{pad}{self.pick(self.scalars)} <- {self.expression()}"
        if k < 0.60:
            if self.r.random() < 0.2:
                return f"{pad}m[{self.index(1)}, {self.index(1)}] <- {self.expression()}"
            return f"{pad}{self.pick(self.vectors)}{self.pick(['[{}]', '[{}]', '[[{}]]']).format(self.index(1))} <- {self.expression()}"
        if k < 0.80 or depth > 2:
            out = f"{pad}if ({self.condition(1)}) {{\n{self.block(depth + 1, pad)}\n{pad}}}"
            if self.r.random() < 0.4:
                out += f" else {{\n{self.block(depth + 1, pad)}\n{pad}}}"
            return out
        if k < 0.86 and self.loops:
            return f"{pad}if ({self.condition(1)}) {self.pick(['next', 'break'])}"
        return self.loop(depth, pad)

    def loop(self, depth, pad):
        if self.r.random() < 0.25:
            w = f"w{depth}"
            body = self.block(depth + 1, pad)
            return f"{pad}{w} <- 0L\n{pad}while ({w} < {self.r.randint(2, 12)}L && ({self.condition(2)} || TRUE)) {{\n{pad}  {w} <- {w} + 1L\n{body}\n{pad}}}"
        i = "ijk"[depth % 3]
        span = self.pick(["1:6", "1:12", "9:2", "seq_along(x)", "seq_len(7)", "x", "l", "1:n0", "c(2, 4, 1)", "2:length(y)"])
        self.loops.append(i)
        body = self.block(depth + 1, pad)
        self.loops.pop()
        return f"{pad}for ({i} in {span}) {{\n{body}\n{pad}}}"

    def block(self, depth, pad):
        return "\n".join(self.statement(depth, pad + "  ") for _ in range(self.r.randint(1, 3)))

    def function(self, name):
        self.scalars, self.budget, self.vectors = ["p", "q"], 9, []
        body = self.simple(0)
        self.scalars, self.vectors = ["a", "b", "u", "n"], ["x", "y", "z", "l"]
        return f"  {name} <- function(p, q) {body}"

    def simple(self, depth):
        self.budget -= 1
        k = self.r.random()
        if depth > 2 or self.budget < 0 or k < 0.3:
            return self.pick(["p", "q", "p", self.constant()])
        a, b = self.simple(depth + 1), self.simple(depth + 1)
        if k < 0.75:
            return f"({a} {self.pick(['+', '-', '*', '/', '%%', '%/%', '^'])} {b})"
        if k < 0.9:
            return f"(if ({a} {self.pick(['<', '>=', '=='])} {b}) {self.simple(depth + 1)} else {self.simple(depth + 1)})"
        return f"{{ t <- {a}; if (t > {self.constant()}) t <- t + 1; t * {b} }}"

    def text(self, number):
        r = self.r
        some = lambda items, n: ", ".join(r.choice(items[:6]) if r.random() < 0.93 else r.choice(items) for _ in range(n))
        lines = [f"run({number}, function() {{"]
        lines += [self.function(f"f{at}") for at in (1, 2)]
        lines += ["  f3 <- function(p, q) if (p < 1) q else f3(p - 1, q + 1)"]
        self.budget = r.choice([10, 26, 50])
        lines += [f"  a <- {self.constant()}; b <- {self.constant()}; u <- {self.constant()}; n <- {r.randint(1, 6)}L; n0 <- {r.randint(1, 9)}"]
        lines += [f"  x <- c({some(REALS, 8)}); y <- c({some(INTS, 6)}); z <- numeric(5); l <- c(TRUE, FALSE, {r.choice(['TRUE', 'NA'])}, TRUE)"]
        lines += ["  m <- matrix(as.numeric(1:12), 3)"]
        if r.random() < 0.2:
            lines += ["  z <- x"]
        lines += [self.loop(0, "  ") for _ in range(r.randint(1, 2))]
        lines += ["  list(a, b, u, n, x, y, z, l, m)", "})"]
        return "\n".join(lines)


print('''# Whether NaN and NA together give NaN or NA is not defined, so both print as NA.
# Whether GNU R shows the code or the value in the call of a failed assignment depends on when it compiled the function.
plain <- function(call) sub("value = .*", "value = ...)", paste(deparse(call), collapse = " "))
run <- function(number, f) {
  notes <- character()
  value <- withCallingHandlers(tryCatch(f(), error = function(e) paste("error:", conditionMessage(e), plain(conditionCall(e)))),
    warning = function(w) { notes <<- c(notes, paste(conditionMessage(w), plain(conditionCall(w)))); invokeRestart("muffleWarning") })
  cat("#", number, "\\n")
  if (is.character(value)) cat(value, "\\n") else for (x in value) cat(typeof(x), trimws(sub("NaN", "NA", format(x, digits = 17, justify = "none"))), "\\n")
  if (length(notes)) cat("warnings:", length(notes), unique(notes), sep = "\\n")
}''')
for number in range(COUNT):
    print(Program(random.Random(SEED * 1_000_003 + number)).text(number))
