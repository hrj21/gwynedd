START_POSITION <- c(29L, 29L)

# The map: a grid of terrain tiles, the player's position, and fog of war.
World <- R6Class(
  "World",
  public = list(
    tiles  = NULL,
    pos    = NULL,
    n_rows = NULL,
    n_cols = NULL,

    initialize = function(tiles = load_tiles(), start = START_POSITION) {
      self$tiles  <- tiles
      self$n_rows <- max(tiles$row)
      self$n_cols <- max(tiles$col)
      self$move_to(start[[1L]], start[[2L]])
    },

    index = function(row, col) {
      (row - 1L) * self$n_cols + col
    },

    in_bounds = function(row, col) {
      row >= 1L && row <= self$n_rows && col >= 1L && col <= self$n_cols
    },

    # Vectorised in_bounds().
    in_bounds_vec = function(row, col) {
      row >= 1L & row <= self$n_rows & col >= 1L & col <= self$n_cols
    },

    # The tile at (row, col), defaulting to the player's tile.
    tile = function(row = self$pos[[1L]], col = self$pos[[2L]]) {
      as.list(self$tiles[self$index(row, col), , drop = FALSE])
    },

    is_passable = function(row, col) {
      self$tile(row, col)$group != "Water"
    },

    # Which map edges would a step of (drow, dcol) cross?
    border_hits = function(drow, dcol) {
      hits <- character()
      if (self$pos[[1L]] + drow < 1L)           hits <- c(hits, "north")
      if (self$pos[[1L]] + drow > self$n_rows)  hits <- c(hits, "south")
      if (self$pos[[2L]] + dcol > self$n_cols)  hits <- c(hits, "east")
      if (self$pos[[2L]] + dcol < 1L)           hits <- c(hits, "west")
      hits
    },

    move_to = function(row, col) {
      stopifnot(self$in_bounds(row, col))
      self$pos <- c(as.integer(row), as.integer(col))
      self$reveal(row, col)
      invisible(self)
    },

    # Mark tiles within `radius` of (row, col) as seen.
    reveal = function(row, col, radius = 1L) {
      rows <- seq(max(1L, row - radius), min(self$n_rows, row + radius))
      cols <- seq(max(1L, col - radius), min(self$n_cols, col + radius))
      idx <- as.vector(outer(rows, cols, self$index))
      self$tiles$seen[idx] <- TRUE
      invisible(self)
    },

    # Mark tiles within `radius` of (row, col) as seen, using straight-line
    # distance. Returns how many tiles were newly revealed.
    reveal_disc = function(row, col, radius) {
      reach <- floor(radius)
      cells <- expand.grid(
        row = seq(max(1L, row - reach), min(self$n_rows, row + reach)),
        col = seq(max(1L, col - reach), min(self$n_cols, col + reach))
      )
      inside <- (cells$row - row)^2 + (cells$col - col)^2 <= radius^2
      idx <- self$index(cells$row[inside], cells$col[inside])
      newly <- sum(!self$tiles$seen[idx])
      self$tiles$seen[idx] <- TRUE
      invisible(newly)
    },

    to_list = function() {
      list(pos = self$pos, seen = which(self$tiles$seen))
    },

    restore = function(x) {
      seen <- rep(FALSE, nrow(self$tiles))
      seen[x$seen] <- TRUE
      self$tiles$seen <- seen
      self$pos <- as.integer(x$pos)
      invisible(self)
    }
  )
)
