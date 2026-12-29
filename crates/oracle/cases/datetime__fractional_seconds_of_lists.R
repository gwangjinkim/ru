# Fractional seconds of a date-time list.
cat("-- os3\n")
dlt <- .POSIXlt(list(sec = c(-999, 10000 + c(1:10, -Inf, NA)) + pi, min = 45L, hour = c(21L, 3L, NA, 4L), mday = 6L, mon = c(0:11, NA, 1:2), year = 116L, wday = 2L, yday = 340L, isdst = -1L)); format(dlt, "%Y-%m-%d %H:%M:%OS3"); format(dlt); format(dlt, "%H:%M:%S"); format(dlt, "%OS6")
