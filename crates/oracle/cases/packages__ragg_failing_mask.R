# oracle: requires ragg
# ragg protects its drawing callbacks with R_UnwindProtect and no continuation token.
library(grid)
registerS3method("makeContent", "failing_grob", function(x) stop("boom"), envir = asNamespace("grid"))
failing <- grob(cl = "failing_grob")
ragg::agg_capture(width = 100, height = 100, units = "px")
print(try(grid.rect(gp = gpar(fill = "red"), vp = viewport(mask = failing)), silent = TRUE))
print(try(grid.group(failing), silent = TRUE))
grid.newpage()
grid.rect(gp = gpar(fill = "blue"))
print(dev.capture()[50, 50])
suppressWarnings(invisible(dev.off()))
