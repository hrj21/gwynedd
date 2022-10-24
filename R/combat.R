combat <- function() {
  if(runif(1, 0, 1) <= 0.167 - (game_state$player_stats$luck / 120)) {
    # initiate combat
    game_state$combat_status$In_combat <<- TRUE
    
    # select enemy
    current_type <- dplyr::filter(game_state$world, Current_loc)$Type
    ## plain
    if(grepl("Plain", current_type)) {
      # Mari Lwyd
      # Gwyllgi
      # Gwrach
      # Draig
      
    }
    
    ## grass
    else if(grepl("Grass", current_type)) {
      # Mari Lwyd
      # Gwyllgi
      # Gwrach
      # Draig
      # Morgen
      # Blodyn drwg
    }
    
    ## ice
    else if(grepl("Ice", current_type)) {
      # Llew Eira
      # Cawr
      # Gwrach
      # Morgen
    }
    
    ## mud
    else if(grepl("Mud", current_type)) {
      # soldier - pike
      # soldier - club
      # soldier - shield
      # Afanc
      # Llamhigyn Y Dwr
    }
    
    ## building
    else if(grepl("Building", current_type)) {
      # soldier - pike
      # soldier - club
      # soldier - shield
      # Gwrach
      
    }
  }
}