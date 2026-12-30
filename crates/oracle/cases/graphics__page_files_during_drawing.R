# Each page's file is complete as soon as the next page starts, so a script can read it while the
# device is still open (xfun's record() does). TIFF creates a page's file when the page ends.
directory <- tempfile("pages")
for (name in c("png", "svg", "jpeg", "tiff", "bmp", "cairo_pdf")) {
  dir.create(directory)
  arguments <- list(file.path(directory, "a%d"))
  if (name == "cairo_pdf") arguments$onefile <- FALSE
  do.call(name, arguments)
  show <- function() {
    files <- list.files(directory, full.names = TRUE)
    cat(name, paste(basename(files), file.size(files) > 0), "\n")
  }
  show()
  for (page in 1:3) {
    plot(page)
    show()
  }
  invisible(dev.off())
  show()
  unlink(directory, recursive = TRUE)
}

# pdf(NULL) defines no group and never runs the drawing functions.
pdf(NULL)
grid::grid.group(grid::rectGrob(), "over", grid::rectGrob())
invisible(dev.off())
