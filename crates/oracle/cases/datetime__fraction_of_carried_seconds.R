# The fraction of a second that lies outside its minute is formatted after the carry.
x <- .POSIXlt(list(sec = c(-999 + pi, 60.5, 61.25, -0.5, 59.999), min = 45L, hour = 21L, mday = 6L, mon = 0L, year = 116L, wday = 2L, yday = 5L, isdst = -1L))
format(x, "%H:%M:%OS3")
