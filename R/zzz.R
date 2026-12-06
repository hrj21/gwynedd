.onAttach <- function(libname, pkgname) {
  banners <- list.files(extdata_path(), pattern = "^banner_.*\\.txt$", full.names = TRUE)
  banner  <- paste(readLines(pick(banners), encoding = "UTF-8", warn = FALSE), collapse = "\n")

  packageStartupMessage("\n", banner)
  packageStartupMessage(crayon::bold(crayon::cyan(read_text("epigraph.txt"))))
  packageStartupMessage("\n", read_text("intro.txt"))
  packageStartupMessage(
    "\nUse ", crayon::bold("new_game()"), " to begin your adventure, or ",
    crayon::bold("load_game()"), " to continue one in progress."
  )
}
