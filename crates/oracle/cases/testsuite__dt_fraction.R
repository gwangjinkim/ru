# From GNU R's own test scripts: dt fraction.
d <- as.POSIXlt("2016-01-06 21:28:24.1415", tz="UTC")
format(d, "%OS3")
d <- structure(list(sec=24.141, min=28L, hour=21L, mday=6L, mon=0L, year=116L, wday=NA, yday=NA, isdst=-1L), class=c("POSIXlt","POSIXt"),tzone="UTC")
format(d,"%Y-%m-%d %H:%M:%OS3")
d$sec <- -995.858
format(d,"%H:%M:%OS3")
