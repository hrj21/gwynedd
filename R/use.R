#' use
#'
#' @description
#' Use inventory items.
#' 
#'
#' @export
#'
use <- function() {
  useables <- c("Healing cawl") # add more here
  
  # Get indices in 'inventory' that are also in 'useables'
  usable_indices <- which(game_state$inventory$Items %in% useables)
  
  # Create the menu options based on those indices
  available_useables <- game_state$inventory$Items[usable_indices]
  
  if (length(available_useables) == 0) {
    message("You rummage through your pack... but you have no useable items!")
    return(invisible(NULL))
  } else {
    # Show menu
    choice <- menu(available_useables, title = "Choose a useable item (0 to cancel):")
    
    if (choice == 0) {
      return(invisible(NULL))
    } else {
      # Get the actual index in the original 'useables' vector
      selected_index <- usable_indices[choice]
      
      # Get the selected item
      result <- game_state$inventory$Items[selected_index]
      
      # Remove it from inventory
      game_state$inventory$Items <- game_state$inventory$Items[-selected_index]
    }
  }
  
  # healing cawl
  if(result == "Healing cawl") {
    if(game_state$player_stats$Health >= game_state$player_stats$MaxHealth) {
      message("You are already at maximum health.")
      return(invisible(NULL))
    } else {
      old_health <- game_state$player_stats$Health 
      new_health <- min(old_health + 5, game_state$player_stats$MaxHealth)
      game_state$player_stats$Health <- new_health
      message(paste("You healed", new_health - old_health, "points."))
      map()
    }
    
  }
  
}
