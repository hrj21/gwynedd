#' Show the game instructions
#'
#' @return Invisibly, `NULL`.
#' @examples
#' if (interactive()) {
#'   instructions()
#' }
#' @export
instructions <- function() {
  ui_say(
    "\nUse ", ui_bold("n(), e(), s(), w()"), " to move North, East, South, and West.",
    "\nYou can move diagonally using ", ui_bold("ne(), se(), sw(), and nw()"), ".",
    "\n\nUse ", ui_bold("inventory()"), " to see your items, ",
    ui_bold("use_item()"), " to use them and ", ui_bold("map()"), " to check your map.",
    "\n\nUse ", ui_bold("quests()"), " to review your quests, ",
    ui_bold("achievements()"), " to see what you have earned and ",
    ui_bold("level_up()"), " to improve your traits when you level up.",
    "\n\nUse ", ui_bold("save_game()"), " and ", ui_bold("load_game()"),
    " to save and load your game.",
    "\n\nYou can print these instructions again using ", ui_bold("instructions()"), "\n"
  )
  invisible(NULL)
}

#' Show your inventory
#'
#' @return Invisibly, `NULL`.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   inventory()
#' }
#' @export
inventory <- function() {
  player <- get_game()$player
  ui_say("Gold: ", player$gold)
  ui_say("Items:\n", paste0("  ", item_labels(player), collapse = "\n"))
  invisible(NULL)
}

#' Use an item from your inventory
#'
#' @return Invisibly, `NULL`.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   # Choose a usable item, such as a healing cawl, from a menu:
#'   use_item()
#' }
#' @export
use_item <- function() {
  game <- get_game()
  if (use_item_menu(game$player, game)) {
    game$update_achievements()
    ui_redraw_map(game)
  }
  invisible(NULL)
}

#' Show your active and completed quests
#'
#' @return Invisibly, `NULL`.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   quests()
#' }
#' @export
quests <- function() {
  visible <- get_game()$visible_quests()
  status_order <- vapply(visible, function(q) q$status, character(1))
  visible <- visible[order(status_order)]

  entries <- vapply(
    visible,
    function(q) {
      paste0(
        ui_bold(q$name), " [", q$status, "]\n",
        paste(strwrap(q$description, width = 76L, indent = 2L, exdent = 2L), collapse = "\n")
      )
    },
    character(1)
  )
  ui_say(paste(entries, collapse = "\n\n"))
  invisible(NULL)
}

#' Improve your traits after levelling up
#'
#' @description
#' Spend level-ups on one of four traits:
#'
#' * **Dexterity** increases the likelihood of your attacks landing.
#' * **Strength** increases the damage of your attacks and your maximum health.
#' * **Agility** decreases the likelihood of enemy attacks landing.
#' * **Luck** increases the gold you find and decreases the probability of being
#'   ambushed.
#'
#' @return Invisibly, `NULL`.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   # Does nothing until you have enough experience to level up:
#'   level_up()
#' }
#' @export
level_up <- function() {
  game   <- get_game()
  player <- game$player

  if (player$level_ups < 1L) {
    ui_say("You have not leveled up.")
    return(invisible(NULL))
  }

  while (player$level_ups > 0L) {
    choice <- ui_menu(
      paste0(TRAITS, " (", TRAIT_DESCRIPTIONS[TRAITS], ")"),
      title = paste0(
        "You have ", player$level_ups, " level-up", if (player$level_ups > 1L) "s",
        " remaining. Choose a trait to improve:"
      )
    )
    if (choice == 0L) {
      ui_say("Level-up cancelled.")
      break
    }
    if (!player$improve(TRAITS[[choice]])) {
      ui_say(TRAITS[[choice]], " is already fully upgraded! Choose another trait.")
    }
  }

  game$update_achievements()
  ui_redraw_map(game)
  invisible(NULL)
}
