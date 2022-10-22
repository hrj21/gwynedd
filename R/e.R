#' e
#' @description Travel East
#' @export
#'
e <- function() {
  current <- dplyr::filter(game_state$map_layout, Current_loc)
  
  if(current$Latitude == 30) {
    message("East lies the way to the Imperial capital. One day we will take it, but today we fight for Gwynedd.")
  } 
  
  else {
    new <- dplyr::filter(
      game_state$map_layout, 
      Latitude == current$Latitude + 1 & Longitude == current$Longitude
    )
    
    if(new$Type == "Water") {
      message("The water is cold and dark, and swells violently. I would surely drown.")
    } 
    
    else {
      game_state$map_layout <<- dplyr::mutate(
        game_state$map_layout,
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
      
      map()
      
    }
  }
}