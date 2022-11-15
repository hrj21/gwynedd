combat <- function() {
  if(runif(1, 0, 1) <= 0.2 - (game_state$player_stats$Luck / 120)) {
    # initiate combat
    game_state$combat_status$In_combat <<- TRUE
    
    # select enemy
    current_type <- dplyr::filter(game_state$world, Current_loc)$Type
    ## plain
    if(grepl("Plain", current_type)) {
      enemy <- sample(
        c("Mari Lwyd", "Gwyllgi", "Gwrach", "Draig"),
        size = 1,
        prob = c(0.3, 0.3, 0.3, 0.1)
      )
    }
    
    ## grass
    else if(grepl("Grass", current_type)) {
      enemy <- sample(
        c("Mari Lwyd", "Gwyllgi", "Gwrach", "Draig", "Morgen", "Blodyn Drwg"),
        size = 1,
        prob = c(0.1, 0.2, 0.2, 0.1, 0.2, 0.2)
      )
    }
    
    ## ice
    else if(grepl("Ice", current_type)) {
      enemy <- sample(
        c("Llew Eira", "Cawr", "Gwrach", "Morgen"),
        size = 1,
        prob = c(0.3, 0.3, 0.2, 0.2)
      )
    }
    
    ## mud
    else if(grepl("Mud", current_type)) {
      enemy <- sample(
        c("Soldier - Pike", "Soldier - Club", "Soldier - Shield", "Afanc", "Llamhigyn Y Dwr"),
        size = 1,
        prob = c(0.2, 0.2, 0.2, 0.2, 0.2)
      )
    }
    
    ## building
    else if(grepl("Building", current_type)) {
      enemy <- sample(
        c("Soldier - Pike", "Soldier - Club", "Soldier - Shield", "Gwrach"),
        size = 1,
        prob = c(0.2, 0.2, 0.2, 0.3)
      )
    }
    
    game_state$combat_status <<-
      dplyr::filter(game_state$enemy_lut, Enemy == enemy) |> 
      dplyr::mutate(
        Enemy_level = max(c(sample(c(-2, -1, 0, 1, 2), 1, prob = c(0.1, 0.2, 0.4, 0.2, 0.1)) + game_state$player_stats$Level, 1)),
        across(where(is.integer), function(.) min(c(max(floor(c(. + Enemy_level/2), 1))), 10))
        )
    
    message("You are being attacked by a ", game_state$combat_status$Enemy, "! \n \n", game_state$combat_status$Enemy_desc)
    
    action <- 0
    
    while(action == 0) {
      action <- menu(c("Attack", "Use item", "Flee"), title = "What action will you take?")
    }
    
    if(action == 1) {
      message("You attack. ")
      
      
      # for (i in 0:101) {
      #   svMisc::progress(i, progress.bar = TRUE, max.value = 100)
      #   Sys.sleep(0.01)
      #   if (i == 101) message("\nDone!")
      # }
      
      game_state$combat_status <<- tibble::tibble(
        In_combat        = FALSE,
        Enemy            = NA_character_,
        Enemy_level      = NA_integer_,
        Enemy_health     = NA_integer_,
        Enemy_armour     = NA_integer_,
        Enemy_dexterity  = NA_integer_,
        Enemy_strength   = NA_integer_,
        Enemy_agility    = NA_integer_
      )
    }
    
    if(action == 2) {
      message("You used an item")
      
      game_state$combat_status <<- tibble::tibble(
        In_combat        = FALSE,
        Enemy            = NA_character_,
        Enemy_level      = NA_integer_,
        Enemy_health     = NA_integer_,
        Enemy_armour     = NA_integer_,
        Enemy_dexterity  = NA_integer_,
        Enemy_strength   = NA_integer_,
        Enemy_agility    = NA_integer_
      )
    }
    
    if(action == 3) {
      message("You ran away")
      
      game_state$combat_status <<- tibble::tibble(
        In_combat        = FALSE,
        Enemy            = NA_character_,
        Enemy_level      = NA_integer_,
        Enemy_health     = NA_integer_,
        Enemy_armour     = NA_integer_,
        Enemy_dexterity  = NA_integer_,
        Enemy_strength   = NA_integer_,
        Enemy_agility    = NA_integer_
      )
    }
  }


  print(game_state$combat_status)
  
}