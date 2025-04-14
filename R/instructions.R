#' instructions
#'
#' @description
#' Displays the game instructions.
#' 
#'
#' @export
#'
instructions <- function() {
  message(
    paste("\nUse", crayon::bold("n(), e(), s(), w()"), "to move North, East, South, and West.",
    "\nYou can move diagonally using", crayon::bold("ne(), se(), sw(), and nw().")),
    "\n\nUse ", crayon::bold("inventory()"), " to see your items and ", 
    crayon::bold("map()"), " to check your map.\n\nUse ", 
    crayon::bold("save_game()"), " and ", crayon::bold("load_game()"), 
    " to save and load your game.",
    "\n\nYou can print these instructions again using ", crayon::bold("instructions()")
  )
}