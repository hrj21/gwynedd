#' level_up
#'
#' @description
#' Used to upgrade one of Dexterity, Strength, Agility, and Luck once the player has
#' leveled up.
#' 
#' Dexterity increases likelihood of your attacks landing.
#' 
#' Strength increases the damage of your attacks and increases your maximum health.
#' 
#' Agility decreases likelihood of enemy attacks landing.
#' 
#' Luck increases the amount of gold you find and decreases the probability of being ambushed.
#' 
#'
#' @export
#'
level_up <- function() {
  
  if (game_state$player_stats$LevelUps < 1) {
    message("You have not leveled up.")
    return(invisible(NULL))
  } else {
    traits <- c("Dexterity", "Strength", "Agility", "Luck")
    
    while (game_state$player_stats$LevelUps > 0) {
      choice <- menu(traits, title = paste0(
        "You have ", game_state$player_stats$LevelUps, 
        " level-up", ifelse(game_state$player_stats$LevelUps > 1, "s", ""), 
        " remaining. Choose a trait to improve:"
      ))
      
      if (choice == 0) {
        message("Level-up cancelled.")
        break
      }
      
      selected_trait <- traits[choice]
      
      if (game_state$player_stats[[selected_trait]] >= 10) {
        message(paste0(selected_trait, " is already fully upgraded! Choose another trait."))
        next
      }
      
      if (choice == 2) {
        game_state$player_stats$MaxHealth <- game_state$player_stats$MaxHealth + 1
      }
      
      game_state$player_stats[[selected_trait]] <<- game_state$player_stats[[selected_trait]] + 1
      game_state$player_stats$LevelUps <<- game_state$player_stats$LevelUps - 1
    }
    
    map()
  }
}