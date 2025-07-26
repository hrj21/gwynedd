#' load_game
#'
#' @description
#' Load the game state 
#'
#' @param filename Path to save file
#'
#' @export
#'
load_game <- function(filename) {
  temp <- tryCatch(readRDS(filename), error = function(e) {
    message("Failed to read save file: ", basename(filename))
    message("Reason: ", e$message)
    return(NULL)
  })
  
  if (is.null(temp)) return(invisible(NULL))  # Stop if reading failed
  
  env_names <- c("enemy_lut", "inventory", "player_stats", "world", "combat_status", "xp_table", "quests")
  
  has_valid_names <- tryCatch({
    !is.null(names(temp)) && all(sort(names(temp)) == sort(env_names))
  }, error = function(e) {
    FALSE
  })
  
  if (has_valid_names) {
    game_state <<- temp  # Assign to global environment (if intentional)
    message(paste("Save file", basename(filename), "successfully restored."))
  } else {
    message(paste("File", basename(filename), "is not a valid save file."))
  }
  
  rm(temp)
  map()
}
