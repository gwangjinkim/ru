# The unit conversions follow the figure region, the lines and characters the device's edge.
f <- tempfile()
pdf(f)
units <- c("inches", "device", "ndc", "nfc", "npc", "nic", "lines", "chars")
show <- function() for (u in units) {
    cat(u, format(grconvertX(c(1, 4), "user", u), digits = 7),
        format(grconvertY(c(1, 4), "user", u), digits = 7),
        format(grconvertX(1, u, "user"), digits = 7), "\n")
}
plot(1:4)
show()
op <- par(omd = c(0.1, 0.9, 0.1, 0.9), mfrow = c(1, 2))
plot(1:4)
show()
par(op)
par(mfrow = c(1, 1), cex = 2, mex = 1.5)
plot(1:4)
show()
length(strwidth(expression(sum(x), y)))
recordGraphics(NULL, list(), globalenv())
invisible(dev.off())
for (device in list(pdf, postscript)) {
    device(tempfile())
    print(unlist(dev.capabilities()[c("semiTransparency", "transparentBackground", "rasterImage")]))
    invisible(dev.off())
}
