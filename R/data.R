# Game content lives in inst/extdata so it can be edited without touching code:
#   map.csv         30 x 30 grid of terrain types (no header)
#   terrain.csv     type, group, colour
#   pois.csv        row, col, name, symbol (ggplot2 shape 21-25 used on the map),
#                   description (optional text shown on every visit)
#   enemies.csv     enemy base stats
#   encounters.csv  which enemies spawn on which terrain group, and how often
#   ambient.csv     flavour text per terrain group

extdata_path <- function(...) {
  system.file("extdata", ..., package = "gwynedd", mustWork = TRUE)
}

read_table <- function(file) {
  utils::read.csv(
    extdata_path(file),
    stringsAsFactors = FALSE,
    strip.white = TRUE,
    encoding = "UTF-8"
  )
}

read_text <- function(file) {
  paste(readLines(extdata_path(file), encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

# Build the tile table: one row per map cell, in row-major order.
load_tiles <- function() {
  grid <- as.matrix(utils::read.csv(
    extdata_path("map.csv"),
    header = FALSE,
    colClasses = "character",
    strip.white = TRUE
  ))
  dimnames(grid) <- NULL
  n_rows <- nrow(grid)
  n_cols <- ncol(grid)

  terrain <- read_table("terrain.csv")
  type <- as.vector(t(grid))
  unknown <- setdiff(unique(type), terrain$type)
  if (length(unknown) > 0L) {
    stop("Unknown terrain type(s) in map.csv: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  lookup <- match(type, terrain$type)

  tiles <- data.frame(
    row    = rep(seq_len(n_rows), each = n_cols),
    col    = rep(seq_len(n_cols), times = n_rows),
    type   = type,
    group  = terrain$group[lookup],
    colour = terrain$colour[lookup],
    poi    = NA_character_,
    symbol = NA_integer_,
    seen   = FALSE,
    stringsAsFactors = FALSE
  )

  pois <- read_table("pois.csv")
  poi_index <- (pois$row - 1L) * n_cols + pois$col
  tiles$poi[poi_index]    <- pois$name
  tiles$symbol[poi_index] <- pois$symbol
  tiles
}
