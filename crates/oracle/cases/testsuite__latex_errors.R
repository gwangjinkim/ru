# From GNU R's own test scripts: latex errors.
library(tools)
try(parseLatex("{"))
parseLatex("\\begin{foo}\\end{foo}")
try(parseLatex("\\begin{foo} abc \\end{bar}"))
parseLatex("\\newcommand{\\test}{\\begin{foo}}")
try(parseLatex("a}"))
try(parseLatex("$x"))
