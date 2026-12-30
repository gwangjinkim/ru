# Text widths, plot regions, axis ticks and unit conversions to the last bit on the paper devices.
h <- function(...) cat(sprintf("%a", c(...)), "\n")
f <- tempfile()
for (dev in c("pdf","postscript")) { r <- try(switch(dev, pdf=pdf(f), postscript=postscript(f)), silent=TRUE); if (inherits(r,"try-error")) { cat(dev,"none\n"); next }
cat(dev, "\n"); plot.new(); plot.window(c(0.1,7.3), c(-3,11))
for (u in c("user","figure","inches")) for (cex in c(1,.7,1.3)) h(strwidth(c("abc","Hello, World","W","iiiiii"), u, cex=cex), strheight(c("abc","A\nB"), u, cex=cex))
h(par("usr"), par("pin"), par("plt"), par("cin"), par("cra"), par("cxy"), par("mai"), par("fin"), par("csi"))
h(grconvertX(c(.1,.37,2), "user", "inches"), grconvertX(c(.1,.37,2), "npc", "device"), grconvertY(c(.1,.37,2), "ndc", "lines"), grconvertY(c(.1,.37,2),"inches","user"))
h(axTicks(1), axTicks(2)); h(pretty(c(.1,.773))); h(unlist(legend("top", c("a","bcd"), pch=1:2)$rect)); h(unlist(xinch(.3)),yinch(.7)); plot(c(1,3.3,7), c(2,9.1,4), log="x"); h(par("usr"), par("xaxp"), axTicks(1)); layout(matrix(1:6,2), widths=c(1,2.2,.7)); for (i in 1:3) { plot.new(); h(par("fig"), par("plt"), par("fin"), strwidth("abc","inches")) }
invisible(dev.off()) }
h(contourLines(volcano)[[3]]$x[1:9]); h(chull(cbind(cos(1:9),sin(1:9)))); h(unlist(boxplot.stats(c(1.1,2,3.7,99))$stats)); h(xy.coords(1:3,4:6)$x); h(convertColor(cbind(.1,.4,.7),"sRGB","Lab")); h(rgb2hsv(12,200,77)); h(as.vector(col2rgb(hsv(.31,.7,.9)))); cat(hcl(seq(0,300,37),35,85), hcl.colors(7), rainbow(9), gray(.37), colorRampPalette(c("red","blue"))(7), "\n")
library(grid); pdf(f); pushViewport(viewport(width=.7,height=.61,angle=13)); h(convertX(unit(1:3,c("cm","npc","lines")),"inches",TRUE)); h(convertWidth(stringWidth(c("abc","xyz W")),"mm",TRUE)); h(unlist(current.transform())); h(convertHeight(grobHeight(textGrob("Ag",rot=33)),"inches",TRUE), convertWidth(grobWidth(circleGrob(r=.31)),"npc",TRUE)); invisible(dev.off())
