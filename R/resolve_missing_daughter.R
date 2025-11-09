#' resolve_missing_daughter
#'
#' @description
#' Not meant to be called by the player.
#'
#' Handles all triggers and messages for the "Missing daughter" quest
#' @noRd
resolve_missing_daughter <- function(curr_loc) {
  quest <- dplyr::filter(game_state$quests, Name == "Missing daughter")
  
  # Daughter found trigger
  if(curr_loc$Longitude == 22 & curr_loc$Latitude == 20 & quest$Substatus == 0) {
    game_state$quests$Substatus[game_state$quests$Name == "Missing daughter"] <- 1
    
    message(
      "Under her shield lies the body of a young, dead soldier, surrounded
by the foes she killed before she fell. She wears a simple locket around
her neck. You decide her sacrifice entitles her to better than to be left to the 
mercy of the gwyllgi, so you give her a decent burial, taking the locket to 
return to her family."
    )
  }
  
  # Hamlet triggers
  if(curr_loc$Longitude == 26 & curr_loc$Latitude == 22) {
    
    # Hidden quest scenario
    if(quest$Status == "Hidden") {
      
      # Not found daughter yet
      if(quest$Substatus == 0) {
        message(
          paste0("You stumble across a burned hamlet. There are many bodies piled high, 
and those who remain alive are busy digging through rubble and starting to rebuild
what is left of their homes. You are approached by a man wrapped in a shawl, streaked with
blood and dirt.

'Unless my eyes deceive me, you are the Aeriaid', he said. 'Please, you must help me. 
My daughter is a soldier in your army, she was stationed just North-West of here. We have
not heard from her since the battle. Please, you must find her for me, I beg of you!'
        
'Many lives were lost, and I make no promises I can return her to you alive, but I will
look for your daughter and return to you if I have news.'\n\n", 
                 crayon::bold("Quest added"), 
                 ". Use ", crayon::bold("quests()"),  " to display active quests."
          )
        )
        
        game_state$quests$Status[game_state$quests$Name == "Missing daughter"] <- "Active"
        
        # Already found daughter
      } else {
        message(
          paste0("You stumble across a burned hamlet. There are many bodies piled high, 
and those who remain alive are busy digging through rubble and starting to rebuild
what is left of their homes. You are approached by a man wrapped in a shawl, streaked with
blood and dirt.

'Unless my eyes deceive me, you are the Aeriaid', he said. 'Please, you must help me. 
My daughter is a soldier in your army, she was stationed just North-West of here. We have
not heard from her since the battle. Please, you must find her for me, I beg of you!'

'I have been to that part of the battlefield and found this locket on the body of
a young soldier. She had slain many around her, but eventually fell in battle. I am so sorry.'

The man trembled. 'Thank you. I have nothing left now. This gold was for the bakery 
she would start when she returned. I have no need for it now. Take it and use it 
to make the bastards pay.'\n\n", 
                 crayon::bold("Quest complete"), 
                 ". You have gained ", crayon::bold("50 gold"), ". Use ", crayon::bold("quests()"),  " to display active quests."
          )
        )
        
        game_state$quests$Status[game_state$quests$Name == "Missing daughter"] <- "Complete"
        game_state$inventory$Gold <<- game_state$inventory$Gold + 50
      }
      
      # Active quest scenario
    } else if(quest$Status == "Active") {
      
      if(quest$Substatus == 0) {
        message(
          "You are at the burned hamlet.

'My daughter. Have you found her yet?' asks the man wrapped in a shawl.

'No, but I have not yet given up my search.'
"
        )
      } else {
        message(
          paste0("'I have been to that part of the battlefield and found this locket on the body of
a young soldier. She had slain many around her, but eventually fell in battle. I am so sorry.'
               
The man trembled. 'Thank you. I have nothing left now. This gold was for the bakery 
she would start when she returned. I have no need for it now. Take it and use it 
to make the bastards pay.'\n\n", 
                 crayon::bold("Quest complete"), 
                 ". You have gained ", crayon::bold("50 gold"), ". Use ", crayon::bold("quests()"),  " to display active quests."
          )
        )
        
        game_state$quests$Status[game_state$quests$Name == "Missing daughter"] <- "Complete"
        game_state$inventory$Gold <<- game_state$inventory$Gold + 50
      }
      
      # Complete quest scenario
    } else if(quest$Status == "Complete") {
      message(
        "You are at the burned hamlet. The man wrapped in a shawl is looking at 
the open locket, silently weeping."
      )
    }
    
  } # end of hamlet triggers
} # end function
