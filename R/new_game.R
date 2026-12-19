#' Start a new adventure
#'
#' @return Invisibly, `NULL`.
#' @examples
#' if (interactive()) {
#'   new_game()
#' }
#' @export
new_game <- function() {
  ui_say(read_text("opening.txt"))
  instructions()

  game <- set_game(Game$new())
  ui_redraw_map(game)
  invisible(NULL)
}
