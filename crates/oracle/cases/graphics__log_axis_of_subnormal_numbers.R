# A logarithmic axis that starts below the smallest normal number.
cat("-- logaxis\n")
pdf(NULL); options(warn = 1); plot(c(4.94065645841247e-324, 1e-300), log = "y"); plot(2^-(1074:1067), log = "y", xaxt = "n"); par("yaxp")
