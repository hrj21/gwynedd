generic_env_message <- function() {
  current_type <- dplyr::filter(game_state$world, Current_loc)$Type
  
  ## plain
  if(grepl("Plain", current_type)) {
    env_message <- sample(
      c(
        "",
        "A light breeze blows.", 
        "The sun rests low in the sky.", 
        "Black birds circle ominously above you.", 
        "The shriek of a Mari Llwyd echoes from nearby."
      ),
      size = 1,
      prob = c(0.2, 0.2, 0.2, 0.2, 0.2)
    )
  }
  
  ## grass
  else if(grepl("Grass", current_type)) {
    env_message <- sample(
      c(
        "",
        "The wind blows waves that ripple through the long grass.", 
        "A rustling sound comes from a nearby hedge.", 
        "Insects buzz in the air around you.", 
        "You hear the howls of a pack of gwyllgi just over the hill."
      ),
      size = 1,
      prob = c(0.2, 0.2, 0.2, 0.2, 0.2)
    )
  }
  
  ## forest
  else if(grepl("Forest", current_type)) {
    env_message <- sample(
      c(
        "",
        "Water falls from the leaves of a nearby fir tree.", 
        "Strange shadows move among the trees.", 
        "The sound of a twig snapping behind you pierces the stillness.", 
        "The enticing song of a Morgen beckons you to find her."
      ),
      size = 1,
      prob = c(0.2, 0.2, 0.2, 0.2, 0.2)
    )
  }
  
  ## ice
  else if(grepl("Ice", current_type)) {
    env_message <- sample(
      c(
        "",
        "The white snow crunches under foot.", 
        "The wind blows the falling snow into ominous shapes.", 
        "You find the enormous footprint of a cawr.", 
        "The roar of a llew eira echoes in all directions."
      ),
      size = 1,
      prob = c(0.2, 0.2, 0.2, 0.2, 0.2)
    )
  }
  
  ## mud
  else if(grepl("Mud", current_type)) {
    env_message <- sample(
      c(
        "",
        "Your feet make sloppy, suction sounds as you trudge through the mud.", 
        "Rain falls steadily, soaking you through.", 
        "Something long and scaly slithers past your foot.", 
        "You hear the hiss and throat rumble of an afanc nearby."
      ),
      size = 1,
      prob = c(0.2, 0.2, 0.2, 0.2, 0.2)
    )
  }
  
  ## building
  else if(grepl("Building", current_type)) {
    env_message <- sample(
      c(
        "",
        "The sound of marching feet on cobbles fills the air.", 
        "Ragged banners flutter atop poles.", 
        "A bonfire burns.", 
        "There are shouts and laughter from soldiers nearby."
      ),
      size = 1,
      prob = c(0.2, 0.2, 0.2, 0.2, 0.2)
    )
  }
  
  ## building
  else if(grepl("Bridge", current_type)) {
    env_message <- sample(
      c(
        "",
        "Black water rushes and swirls below you.", 
        "A crow watches you as you cross.", 
        "The stone of the bridge is scarred and lichen-covered.", 
        "There are shouts and laughter from soldiers nearby."
      ),
      size = 1,
      prob = c(0.2, 0.2, 0.2, 0.2, 0.2)
    )
  }
  message(env_message)
}