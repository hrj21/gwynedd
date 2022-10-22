#' new_game
#' @description Start a new adventure.
#' @export
#'
new_game <- function() {
  game_state <<- new.env()
  game_state$map_layout <<- gwynedd::map_layout
  map()
}