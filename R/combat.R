#' combat
#'
#' @description
#' Runs the combat engine. Not meant to be called by the user
#' 
#' @noRd
combat <- function() {
  # determine if attacked (based on luck)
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
    
    ## forest
    else if(grepl("Forest", current_type)) {
      enemy <- sample(
        c("Gwyllgi", "Gwrach", "Morgen", "Blodyn Drwg", "Llamhigyn Y Dwr"),
        size = 1,
        prob = c(0.1, 0.1, 0.1, 0.1, 0.4)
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
    
    ## building
    else if(grepl("Bridge", current_type)) {
      enemy <- sample(
        c("Soldier - Pike", "Soldier - Club", "Soldier - Shield"),
        size = 1,
        prob = c(0.3, 0.3, 0.4)
      )
    }
    
    # populate the combat status tibble with enemy stats
    game_state$combat_status <<-
      dplyr::filter(game_state$enemy_lut, Enemy == enemy) |> 
      dplyr::mutate(
        Enemy_level = max(sample(c(-2, -1, 0, 1, 2), 1, prob = c(0.1, 0.2, 0.4, 0.2, 0.1)) + game_state$player_stats$Level, 1),
        across(where(is.integer), function(.) min(max(floor(c(. + Enemy_level/2)), 1), 10))
      )
    
    # generate initial message
    message(
      "__________________________________________________________________________\n",
      "\n You are being attacked by a level ", 
      game_state$combat_status$Enemy_level, 
      " ",
      game_state$combat_status$Enemy, 
      "! \n \n", 
      game_state$combat_status$Enemy_desc,
      "\nThe ",
      game_state$combat_status$Enemy,
      " has ",
      game_state$combat_status$Enemy_health,
      " health and ",
      game_state$combat_status$Enemy_armour,
      " armour. \n"
    )
    
    # start combat loop
    while(!is.na(game_state$combat_status$Enemy_health)) {
      
      # setup action menu
      action <- 0
      
      while(action == 0) {
        action <- menu(c("Attack", "Use item", "Flee"), title = "What action will you take?")
        
        # attack sequence
        if(action == 1) {
          message("You attack. ")
          
          # determine if the attack is successful (based on player dexterity and enemy agility)
          success_prob <- max(0.6, 0.3+(game_state$combat_status$Enemy_agility/ 10) * ((game_state$player_stats$Dexterity - 1) / 9) + 0.7-(game_state$combat_status$Enemy_agility/ 10))
          success <- runif(1, 0, 1) <= success_prob
          
          # determine attack power if any (based on player strength)
          attack_power <- if(!success) {
            0
          } else {
            max(0, sample(game_state$player_stats$Strength:(game_state$player_stats$Strength + 5), size = 1, prob = c(0.29, 0.24, 0.19, 0.14, 0.09, 0.05)))
          }
          
          # determine damage if any (based on enemy armour)
          damage <- max(0, attack_power - game_state$combat_status$Enemy_armour)
          
          # alter enemy health
          game_state$combat_status$Enemy_health <- max(game_state$combat_status$Enemy_health - damage, 0)
          
          # attack outcome message
          message(
            ifelse(success,
                   paste0("Your attack landed!\n", 
                          "Your attack strength was ", 
                          attack_power, 
                          ". The ",
                          game_state$combat_status$Enemy,
                          " has ",
                          game_state$combat_status$Enemy_armour,
                          " armour, so your attack did ",
                          damage,
                          " damage."
                   ), "Your attack missed!")
          )
          
          # check if enemy is dead and  break if so
          if(game_state$combat_status$Enemy_health < 1) {
            message("\nThe ", game_state$combat_status$Enemy, " is dead!")
            
            ## check if gold is dropped
            gold <- rpois(1, game_state$player_stats$Luck * game_state$combat_status$Enemy_level)
            
            if(gold > 0) {
              game_state$inventory$Gold <- game_state$inventory$Gold + gold
              message(
                "\nThe ", 
                game_state$combat_status$Enemy, 
                " dropped ",
                gold,
                " gold."
              )
            }
            
            ## collect XP
            xp <- (game_state$combat_status$Enemy_level + sample(c(0, 1, 2, 3, 4, 5), 1)) * 10
            game_state$player_stats$Experience <- game_state$player_stats$Experience + xp
            
            message("You gained ", xp, " experience.")
            
            ## check for level up
            curr_level <- max(
              game_state$xp_table$Level[game_state$xp_table$Total_XP <= game_state$player_stats$Experience]
            )
            if(curr_level > game_state$player_stats$Level) {
              
              levels_gained <- curr_level - game_state$player_stats$Level
              game_state$player_stats$LevelUps <- game_state$player_stats$LevelUps + levels_gained
              game_state$player_stats$Level <- curr_level
              
              message(paste0(
                "\nYou have leveled up! ",
                "You gained ", levels_gained, " level", ifelse(levels_gained > 1, "s", ""), 
                " and are now level ", curr_level, ". Use ", crayon::bold("level_up()"), 
                " to improve your character traits."
              ))
            }
            
            map()
            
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
            
            break
          }
          
          # determine if the enemy attack is successful (based on enemy dexterity and player agility)
          success_prob <- max(0.5, 0.3+(game_state$player_stats$Agility/ 10) * ((game_state$combat_status$Enemy_dexterity - 1) / 9) + 0.7-(game_state$player_stats$Agility/ 10))
          success <- runif(1, 0, 1) <= success_prob
          message("\nThe ", game_state$combat_status$Enemy, " attacks you.")
          
          # determine damage if any (based on enemy strength and player armour)
          damage <- if(!success) {
            0
          } else {
            max(0, game_state$combat_status$Enemy_strength - game_state$player_stats$Armour)
          }
          
          # alter player health
          game_state$player_stats$Health <- max(game_state$player_stats$Health- damage, 0)
          map()
          
          # attack outcome message
          message(
            ifelse(
              success, 
              paste0("The ", game_state$combat_status$Enemy, "'s attack landed!\n"), 
              paste0("The ", game_state$combat_status$Enemy, "'s attack missed!\n")
            ),
            "The ",
            game_state$combat_status$Enemy,
            " did ",
            damage,
            " damage.\nYou have ",
            game_state$player_stats$Health,
            " health and ",
            game_state$player_stats$Armour,
            " armour."
          )
          
          # test for death
          if(game_state$player_stats$Health < 1) {
            message("You were killed by the ", game_state$combat_status$Enemy, "!")
            message("Your part in this story is over.")
            message("GAME OVER")
            game_state$combat_status$Enemy_health <- NA 
            break
          }
          
          # generate short message
          message(
            "\n__________________________________________________________________________\n",
            "\nYou are being attacked by a level ", 
            game_state$combat_status$Enemy_level, 
            " ",
            game_state$combat_status$Enemy, 
            "! \n", 
            "The ",
            game_state$combat_status$Enemy,
            " has ",
            game_state$combat_status$Enemy_health,
            " health and ",
            game_state$combat_status$Enemy_armour,
            " armour. \n"
          )
          
        }
      }
      
      if (action == 2) {
        repeat {
          useables <- c("Healing cawl")  # add more here
          
          # Find usable items in inventory
          usable_indices <- which(game_state$inventory$Items %in% useables)
          available_useables <- game_state$inventory$Items[usable_indices]
          
          if (length(available_useables) == 0) {
            message("You rummage through your pack... but you have no usable items!")
            break  # Go back to main menu
          }
          
          choice <- menu(available_useables, title = "Select an item to use (0 to cancel):")
          
          if (choice == 0) {
            message("You decided not to use anything.")
            break  # Return to main menu without consuming item or turn
          }
          
          selected_index <- usable_indices[choice]
          item_used <- game_state$inventory$Items[selected_index]
          
          # Flag to determine if item was consumed
          item_consumed <- TRUE
          
          # Apply item effects (expand as needed)
          if (item_used == "Healing cawl") {
            if (game_state$player_stats$Health >= game_state$player_stats$MaxHealth) {
              message("You're already at maximum health.")
              item_consumed <- FALSE
            } else {
              old_health <- game_state$player_stats$Health 
              new_health <- min(old_health + 5, game_state$player_stats$MaxHealth)
              game_state$player_stats$Health <- new_health
              message(paste("You healed", new_health - old_health, "points."))
              map()
            }
          
          # Remove item if consumed
          if (item_consumed) {
            game_state$inventory$Items <- game_state$inventory$Items[-selected_index]
            message("You now have ", game_state$player_stats$Health, " health and ", game_state$player_stats$Armour, " armour.")
            break  # Exit and allow enemy turn
          } else {
            message("You kept the ", item_used, " for later.")
            # Loop again to allow player to pick something else
          }
          }
        }
      }
      
      
      if(action == 3) {
        
        # does player have gold?
        if(game_state$inventory$Gold > 0) {
          # calculate how much gold is lost
          gold_dropped <- max(ceiling(0.1 * game_state$inventory$Gold), 5)
          gold_dropped <- min(gold_dropped, game_state$inventory$Gold)
          message("You ran away but lost ", gold_dropped, " gold while fleeing.")
          game_state$inventory$Gold <- max(game_state$inventory$Gold - gold_dropped, 0)
          map()
          
          # end combat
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
        } else{ # otherwise lose health
          damage <- game_state$combat_status$Enemy_strength
          game_state$player_stats$Health <- max(game_state$player_stats$Health - damage, 0)
          message("You ran away but took ", damage, " damage while fleeing.")
          
          # test for death
          if(game_state$player_stats$Health < 1) {
            message("You were killed by the ", game_state$combat_status$Enemy, "!")
            message("Your part in this story is over.")
            message("GAME OVER")
            game_state$combat_status$Enemy_health <- NA 
            break
          }
          
          # end combat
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
    }
  }
  else {
    generic_env_message()
  }
}



