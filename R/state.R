# The single game in progress lives in this package-level environment, so the
# game never touches the user's global environment.
.state <- new.env(parent = emptyenv())

set_game <- function(game) {
  .state$game <- game
  invisible(game)
}

# Fetch the game in progress. Player-facing commands call this so they fail
# with a helpful message rather than "object 'game_state' not found".
get_game <- function(allow_over = FALSE) {
  game <- .state$game
  if (is.null(game)) {
    stop(
      "No game in progress. Use new_game() to start one or load_game() to continue one.",
      call. = FALSE
    )
  }
  if (game$over && !allow_over) {
    stop(
      "Your adventure has ended. Use new_game() or load_game() to continue.",
      call. = FALSE
    )
  }
  game
}
