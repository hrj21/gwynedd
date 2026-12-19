# All console input/output goes through these helpers. Game rules never call
# message() or menu() directly, which keeps them testable (tests mock these).

ui_say <- function(...) {
  message(...)
}

# Wrap each paragraph to the console width and separate with blank lines.
ui_story <- function(...) {
  width <- min(getOption("width", 80L), 80L) - 2L
  paragraphs <- vapply(
    c(...),
    function(p) paste(strwrap(p, width = width), collapse = "\n"),
    character(1),
    USE.NAMES = FALSE
  )
  message(paste(paragraphs, collapse = "\n\n"))
}

ui_menu <- function(choices, title = NULL) {
  utils::menu(choices, title = title)
}

ui_bold <- function(...) {
  crayon::bold(...)
}

# Announce a newly unlocked achievement.
ui_achievement <- function(a) {
  message("\n*** Achievement unlocked: ", crayon::bold(a$name), " - ", a$description, " ***")
}

ui_redraw_map <- function(game) {
  print(render_map(game))
  invisible(NULL)
}

ui_rule <- function() {
  strrep("_", 74L)
}
