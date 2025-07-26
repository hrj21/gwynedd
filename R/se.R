#' se
#' @description Travel South-East
#' @export
#'
se <- function() {
  current <- dplyr::filter(game_state$world, Current_loc)
  
  if(current$Longitude == 30) {
    message("I am near the border to the Realms of Defon and Cernyw. We are at peace and I wish not to disturb this.")
  } 
  
  if(current$Latitude == 30) {
    message("East lies the way to the Imperial capital. One day we will take it, but today we fight for Gwynedd.")
  } 
  
  else {
    new <- dplyr::filter(
      game_state$world, 
      Longitude == current$Longitude + 1 & Latitude == current$Latitude + 1
    )
    
    if(new$Type == "Water") {
      message("The water is cold and dark, and swells violently. I would surely drown.")
    } 
    
    else {
      game_state$world <<- dplyr::mutate(
        game_state$world,
        Current_loc = dplyr::case_when(
          Longitude == new$Longitude & Latitude == new$Latitude ~ TRUE, 
          TRUE ~ FALSE
        ),
        Seen = dplyr::case_when(
          Longitude %in% c(new$Longitude - 1, new$Longitude, new$Longitude + 1) &
            Latitude %in% c(new$Latitude - 1, new$Latitude, new$Latitude + 1) ~ TRUE,
          TRUE ~ Seen
        ),
        Colour_vis = dplyr::case_when(Seen ~ Colour_base, TRUE ~ "transparent")
      )
      
      # initiate combat if not in POI location
      if(is.na(dplyr::filter(game_state$world, Current_loc)$Location)) {
        combat()
      } else {
        resolve_quests()
      }
      
      # exit cleanly if dead
      if(game_state$player_stats$Health < 1) {
        rm(game_state, pos = 1)
        return(invisible(NULL))
      }
      
      map()
      
    }
  }
}