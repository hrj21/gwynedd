# Developer helpers for testing gwynedd. Not part of the package: this folder is
# excluded from the build (see .Rbuildignore), so end users never see it.
#
# Usage, after devtools::load_all() and new_game():
#   source("dev/debug.R")
#   tp(22, 20)                 # move to row 22, column 20
#   tp("Burned hamlet")        # move to a point of interest by name
#   tp("Burned hamlet", visit = TRUE)  # ...and trigger its quest/description
#   reveal_all()               # remove the fog of war
#   heal()                     # restore full health
#   give("Weldfawr")           # add an item (give("Healing cawl", 3) for several)
#   give_gold(500)
#   items()                    # list every item name you can give

dbg_game <- function() {
  game <- gwynedd:::.state$game
  if (is.null(game)) stop("No game in progress. Run new_game() first.", call. = FALSE)
  game$over <- FALSE
  game
}

dbg_redraw <- function(game) {
  print(gwynedd:::render_map(game))
  invisible(game)
}

tp <- function(row_or_poi, col = NULL, visit = FALSE) {
  game <- dbg_game()
  if (is.character(row_or_poi)) {
    hit <- which(game$world$tiles$poi == row_or_poi)
    if (length(hit) != 1L) {
      stop("No unique POI called '", row_or_poi, "'. Options: ",
           paste(stats::na.omit(game$world$tiles$poi), collapse = ", "), call. = FALSE)
    }
    row <- game$world$tiles$row[[hit]]
    col <- game$world$tiles$col[[hit]]
  } else {
    row <- row_or_poi
  }
  game$world$move_to(row, col)
  if (visit && !is.na(game$world$tile()$poi)) game$visit_poi(game$world$tile()$poi)
  dbg_redraw(game)
}

reveal_all <- function() {
  game <- dbg_game()
  game$world$tiles$seen[] <- TRUE
  dbg_redraw(game)
}

heal <- function() {
  game <- dbg_game()
  game$player$health <- game$player$max_health
  dbg_redraw(game)
}

items <- function() names(gwynedd:::item_catalogue())

give <- function(item, n = 1L) {
  game <- dbg_game()
  gwynedd:::get_item(item) # errors on unknown names
  for (i in seq_len(n)) game$player$add_item(item)
  message("Pack: ", paste(gwynedd:::count_labels(game$player$items), collapse = ", "))
  invisible(game)
}

give_gold <- function(amount) {
  game <- dbg_game()
  game$player$add_gold(amount)
  dbg_redraw(game)
}
