#' Save the game
#'
#' @param filename Name of the save file. Defaults to a time-stamped name.
#' @param path Directory to write the save file to. Defaults to the current
#'   working directory.
#'
#' @return Invisibly, the path of the save file.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   # Save to a temporary folder, then load the game back:
#'   saved <- save_game("my-adventure", path = tempdir())
#'   load_game(saved)
#' }
#' @export
save_game <- function(filename = NULL, path = ".") {
  game <- get_game()

  if (is.null(filename)) {
    filename <- paste("Save", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"))
  }
  if (!dir.exists(path)) {
    stop("Directory does not exist: ", path, call. = FALSE)
  }

  out <- file.path(path, paste0(sub("\\.rds$", "", filename, ignore.case = TRUE), ".RDS"))
  saveRDS(game$to_list(), file = out)
  ui_say("Game saved to ", out)
  invisible(out)
}

#' Load a saved game
#'
#' @param filename Path to a save file created by [save_game()].
#'
#' @return Invisibly, `TRUE` if the game was restored and `FALSE` otherwise.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   saved <- save_game("my-adventure", path = tempdir())
#'   load_game(saved)
#' }
#' @export
load_game <- function(filename) {
  saved <- tryCatch(
    readRDS(filename),
    error = function(e) {
      ui_say("Failed to read save file: ", basename(filename), "\nReason: ", conditionMessage(e))
      NULL
    },
    warning = function(w) {
      ui_say("Failed to read save file: ", basename(filename), "\nReason: ", conditionMessage(w))
      NULL
    }
  )
  if (is.null(saved)) return(invisible(FALSE))

  game <- tryCatch(game_from_save(saved), error = function(e) NULL)
  if (is.null(game)) {
    ui_say("File ", basename(filename), " is not a valid save file.")
    return(invisible(FALSE))
  }

  set_game(game)
  ui_say("Save file ", basename(filename), " successfully restored.")
  ui_redraw_map(game)
  invisible(TRUE)
}

game_from_save <- function(saved) {
  if (is.environment(saved)) {
    saved <- migrate_legacy_save(saved)
  }
  if (!is.list(saved) || !identical(saved$save_version, SAVE_VERSION)) {
    stop("Unrecognised save format.", call. = FALSE)
  }
  restore_game(saved)
}

# Saves from gwynedd 0.0.0.9000 were the whole `game_state` environment.
# Convert one to the current plain-list format.
migrate_legacy_save <- function(env) {
  expected <- c("enemy_lut", "inventory", "player_stats", "world", "combat_status", "xp_table", "quests")
  if (!setequal(names(env), expected)) {
    stop("Unrecognised legacy save.", call. = FALSE)
  }

  stats <- env$player_stats
  player <- list(
    level      = stats$Level,
    experience = stats$Experience,
    health     = stats$Health,
    max_health = stats$MaxHealth,
    armour     = stats$Armour,
    dexterity  = stats$Dexterity,
    strength   = stats$Strength,
    agility    = stats$Agility,
    luck       = stats$Luck,
    level_ups  = stats$LevelUps,
    gold       = env$inventory$Gold,
    items      = as.character(env$inventory$Items)
  )

  world <- env$world
  current <- which(world$Current_loc)
  list(
    save_version = SAVE_VERSION,
    player = player,
    world = list(
      pos  = c(world$Longitude[[current]], world$Latitude[[current]]),
      seen = which(world$Seen)
    ),
    quests = list(
      "Liberate Gwynedd" = list(
        status = env$quests$Status[env$quests$Name == "Liberate Gwynedd"]
      ),
      "Missing daughter" = list(
        status = env$quests$Status[env$quests$Name == "Missing daughter"],
        locket_found = env$quests$Substatus[env$quests$Name == "Missing daughter"] >= 1
      )
    )
  )
}
