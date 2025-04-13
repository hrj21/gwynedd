#' save_game
#'
#' @description
#' Save the game state 
#'
#' @param filename Name given to the save file. If not provided, defaults to time-stamped file.
#' @param path Path to where the save file is written. Defaults to current working directory.
#'
#' @export
#'
save_game <- function(filename = NULL, path = ".") {
  if(is.null(filename)) {
    filename <- paste("Save", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"))
  }
  
  out <- file.path(path, filename)
  out <- sub("\\.rds$", "", out, ignore.case = TRUE)
  out <- paste0(out, ".RDS")
  
  saveRDS(game_state, file = out)
}
  
  