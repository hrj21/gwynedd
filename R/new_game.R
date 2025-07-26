#' new_game
#' @description Start a new adventure.
#' @export
#'
new_game <- function() {
  # opening message
  message(
    "Steel clashes and screams tear through the air as chaos rages around you, 
the stench of blood and fire thick in your lungs. You barely have time to raise 
your sword when the commander of the imperial army slams her war hammer into your 
chest. The world goes black before you even hit the ground. You expect nothing 
more, but suddenly, you're coughing, alive, aching. Straw pricks your skin, and 
rough wool bandages wrap your chest. Two young farmers hover nearby, eyes wide 
with worry and wonder. One steps forward.

'We found you under a pile of bodies once the Imperial army had moved on. We 
weren't sure you would survive.'

'Moved on?' you manage through broken ribs.

'There were huge losses on both sides, but the Empire claimed victory. What remains
of them has set up camp to the North.'

'My sword?' you ask, labouring to sit up. 'I must finish what we started.'

The other farmer shakes his head. 'There was nought with you when we found you...'. 
He helps you as you struggle to your feet. '...we have a rusty short sword over 
the hearth. It isn't very sharp, but it's yours if you wish it.'

After some cawl and mead, you gratefully take linen wraps and the old rusty sword, 
and bid your saviours farewell as you step out onto the fields of Gwynedd to take
back your home.
"
  )
  
instructions()
  
  # create game state environment
  game_state <<- new.env()
  
  # create colours LUT for map
  colours <- c(
    "Ice1"        = "#cccccc", 
    "Ice2"        = "#e6e6e6", 
    "Ice3"        = "#f2f2f2", 
    "Ice4"        = "#f9f9f9",
    "Ice5"        = "white", 
    "Water"       = "#0088aa", 
    "Mud1"        = "#784421", 
    "Mud2"        = "#85512e",
    "Building1"   = "#4d4d4d", 
    "Building2"   = "#666666", 
    "Bridge"      = "#241c1c",
    "IceGrass"    = "#a5b856", 
    "Grass1"      = "#aad400", 
    "Grass2"      = "#ccff00", 
    "Grass3"      = "#ddff55", 
    "Grass4"      = "#eeffaa", 
    "Grass5"      = "#f6ffd5",
    "Forest"      = "#008000", 
    "GrassPlain1" = "#88aa00", 
    "GrassPlain2" = "#6c8017",
    "GrassPlain3" = "#808000", 
    "Plain1"      = "#a0892c", 
    "Plain2"      = "#c8ab37",
    "Plain3"      = "#d3bc5f", 
    "Plain4"      = "#e9ddaf", 
    "Plain5"      = "#f4eed7"
  )
  
  # create game map
  game_state$world <- tibble::tibble(
    Longitude   = rep(1:30, each = 30),
    Latitude    = rep(1:30, 30),
    Seen        = c(rep(FALSE, 837), rep(TRUE, 3), rep(FALSE, 27), rep(TRUE, 3), rep(FALSE, 27), rep(TRUE, 3)),
    Current_loc = c(rep(FALSE, 868), TRUE, rep(FALSE, 31)),
    Type        = c(
      "Ice1", "Ice2", "Ice2", "Ice2", "Ice2", "Ice2", "Ice2", "Ice1","Ice2", "Ice3", "Ice3", "Ice3", "Ice2", "Ice1", "Water", 
      "Water", "Water", "Mud1", "Mud2", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud1", "Building1", "Building2", "Building1", "Mud1", 
      
      "Ice1", "Ice2", "Ice3", "Ice3", "Ice3", "Ice3", "Ice3", "Ice2", "Ice1", "Ice2", "Ice3", "Ice3", "Ice2", "Ice1", "Water",
      "Water", "Mud1", "Mud1", "Mud2", "Mud1", "Building2", "Mud1", "Mud2", "Mud2", "Mud2", "Mud1", "Building2", "Building2", "Building2", "Mud1",
      
      "Ice1", "Ice2", "Ice3", "Ice4", "Ice4", "Ice4", "Ice4", "Ice3", "Ice2", "Ice1", "Ice2", "Ice2", "Ice1", "Water", "Water", 
      "Water", "Mud1", "Mud2", "Mud2", "Mud1", "Mud1", "Mud1", "Mud2" , "Mud2", "Mud2", "Mud1", "Building1", "Building2", "Building1", "Mud1",
      
      "Ice1", "Ice2", "Ice3", "Ice4", "Ice4", "Ice4", "Ice4", "Ice3", "Ice2", "Ice1", "Ice1", "Ice1", "Ice2", "Water", "Water",
      "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud1", "Mud1", "Mud1", "Mud1", "Mud1",
      
      "Ice1", "Ice2", "Ice3", "Ice4", "Ice4", "Ice4", "Ice4", "Ice3", "Ice2", "Ice1", "Ice2", "Ice2", "Ice2", "Water", "Water",
      "Mud1", "Mud1", "Mud1", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2",
      
      "Ice1", "Ice2", "Ice2", "Ice3", "Ice3", "Ice3", "Ice3", "Ice2", "Ice1", "Ice2", "Ice3", "Ice3", "Ice2", "Water", "Water",
      "Mud1", "Mud1", "Building1", "Building2", "Building1", "Mud1", "Mud2", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud1", "Mud1", "Mud1",
      
      "Ice1", "Ice1", "Ice2", "Ice2", "Ice2", "Ice2", "Ice2", "Ice1", "Ice2", "Ice3", "Ice3", "Ice3", "Bridge", "Bridge", "Bridge",
      "Bridge", "Mud1", "Building2", "Building2", "Building2", "Mud1", "Mud2", "Mud1", "Building2", "Mud1", "Mud2", "Mud2", "Mud1", "Building2", "Mud1",
      
      "Ice1", "Ice1", "Ice1", "Ice1", "Ice1", "Ice1", "Ice1", "Ice2", "Ice3" , "Ice3", "Ice3", "Ice3", "Ice3", "Ice2", "Water",
      "Water", "Mud1", "Building1", "Building2", "Building1", "Mud1", "Mud2", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud1", "Mud1", "Mud1",
      
      "Ice1", "Ice1", "IceGrass", "IceGrass", "IceGrass", "IceGrass", "Ice2", "Ice2", "Ice3", "Ice3", "Ice3", "Ice3", "Ice2", "Water", "Water",
      "Mud1", "Mud1", "Mud1", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2",
      
      "Ice1", "IceGrass", "Grass1", "Bridge", "Grass1", "Grass1", "IceGrass", "Ice2", "Ice2", "Ice2", "Ice2", "Ice2", "Water", "Water", "Water",
      "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2",
      
      "IceGrass", "Grass1", "Water", "Bridge", "Water", "Water", "Grass1", "IceGrass", "IceGrass", "IceGrass", "IceGrass", "Water", "Water", "Water", "Water",
      "Mud1", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud1", "Building2", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2",
      
      "Grass1", "Water", "Water", "Bridge", "Grass1", "Water", "Water", "Grass1", "Grass1", "Grass1", "Water", "Water", "Water", "Water", "Water",
      "Water", "Mud1", "Building2", "Mud1", "Mud2", "Mud2", "Mud2", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2",
      
      "Water", "Water", "Grass1", "Grass1", "Grass1", "Grass1", "Water", "Water", "Water", "Water", "Water", "Water", "Water", "Water", "Water",
      "Water", "Mud1", "Mud1", "Mud1", "Mud2", "Mud1", "Mud1", "Mud1", "Mud1", "Mud1", "Mud2", "Mud1", "Mud1", "Mud1", "Mud2",
      
      "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Water", "Water", "Water", "Water", "Water", "Water",
      "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud1", "Building1", "Building2", "Building1", "Mud1", "Mud2", "Mud1", "Building2", "Mud1", "Mud2",
      
      "Grass1", "Forest", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Water", "Water", "Water", "Water", "Water",
      "Water", "Mud1", "Mud2", "Mud2", "Mud2", "Mud1", "Building2", "Building2", "Building2", "Mud1", "Mud2", "Mud1", "Mud1", "Mud1", "Mud2",
      
      "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Water", "Water", "Grass1", "Water",
      "Water", "Water", "Mud1", "Mud1", "Mud1", "Mud1", "Building1", "Building2", "Building1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2",
      
      "Grass1", "Grass1", "Grass1", "Grass2", "Grass2", "Grass2", "Grass2", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1",
      "Water", "Water", "Water", "Water", "Water", "Mud1", "Mud1", "Mud1", "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2",
      
      "Grass1", "Grass1", "Grass2", "Grass3", "Grass3", "Grass3", "Grass3", "Grass2", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", 
      "Grass1", "Water", "Water", "Water", "Water", "Water", "Mud1", "Mud1", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2", "Mud2",
      
      "Grass1", "Grass2", "Grass3", "Grass4", "Grass4", "Grass4", "Grass4", "Grass3", "Grass2", "Grass1", "Grass1", "Forest", "Grass1", "Grass1", "Grass1",
      "Grass1", "GrassPlain1", "GrassPlain2", "Plain1", "Plain1", "Water", "Water", "Water", "Mud1", "Mud2", "Mud2", "Mud2", "Mud1", "Mud1", "Mud2",
      
      "Grass1", "Grass2", "Grass3", "Grass4", "Grass5", "Grass5", "Grass4", "Grass3", "Grass2", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1",
      "GrassPlain1", "GrassPlain2", "Plain1", "Plain1", "Plain1", "Plain1", "Water", "Water", "Water", "Mud1", "Bridge", "Mud1", "Water", "Water", "Mud1",
      
      "Grass1", "Grass1", "Grass2", "Grass3", "Grass4", "Grass5", "Grass4", "Grass3", "Grass2", "Grass2", "Grass1", "Grass1", "Grass1", "Grass1", "GrassPlain1",
      "GrassPlain2", "GrassPlain3", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Water", "Water", "Bridge", "Water", "Water", "Water", "Water",
      
      "Grass1", "Grass1", "Grass1", "Grass2", "Grass3", "Grass4", "Grass4", "Grass3", "Grass2", "Grass2", "Grass1", "Grass1", "Grass1", "GrassPlain1", "GrassPlain2",
      "GrassPlain3", "Plain1", "Plain1", "Plain1", "Plain2", "Plain2", "Plain2", "Plain1", "Plain1", "Water", "Bridge", "Water", "Water", "Water", "Water",
      
      "Grass1", "Grass1", "Grass1", "Grass1", "Grass2", "Grass3", "Grass4", "Grass3", "Grass2", "Grass1", "Grass1", "Grass1", "GrassPlain1", "GrassPlain2", "GrassPlain3",
      "Plain1", "Plain1", "Plain1", "Plain2", "Plain3", "Plain3", "Plain3", "Plain2", "Plain2", "Plain1", "Bridge", "Water", "Water", "Water", "Water",
      
      "Grass1", "Grass1", "Grass1", "Grass2", "Grass3", "Grass4", "Grass4", "Grass3", "Grass2", "Grass1", "Grass1", "GrassPlain1", "GrassPlain2", "GrassPlain3", "Plain1",
      "Plain1", "Plain1", "Plain2", "Plain3", "Plain4", "Plain4", "Plain4", "Plain3", "Plain3", "Plain2", "Plain1", "Plain1", "Plain1", "Plain1", "Water",
      
      "Grass1", "Grass1", "Grass1", "Grass1", "Grass2", "Grass3", "Grass3", "Grass2", "Grass1", "Grass1", "Grass1", "GrassPlain1", "GrassPlain2", "GrassPlain3", "Plain1",
      "Plain1", "Plain1", "Plain2", "Plain3", "Plain4", "Plain5", "Plain5", "Plain4", "Plain4", "Plain3", "Plain2", "Plain1", "Plain1", "Plain1", "Plain1",
      
      "Forest", "Grass1", "Grass1", "Grass1", "Grass1", "Grass2", "Grass2", "Grass1", "Grass1", "Grass1", "Grass1", "GrassPlain1", "GrassPlain2", "GrassPlain3", "Plain1",
      "Plain1", "Plain1", "Plain2", "Plain3", "Plain3", "Plain4", "Plain5", "Plain5", "Plain4", "Plain3", "Plain2", "Plain1", "Plain1", "Plain1", "Plain1",
      
      "Forest", "Forest", "Forest", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "GrassPlain1", "GrassPlain2", "GrassPlain3",
      "Plain1", "Plain1", "Plain1", "Plain2", "Plain2", "Plain3", "Plain4", "Plain4", "Plain3", "Plain2", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1",
      
      "Forest", "Forest", "Forest", "Forest", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "GrassPlain1", "GrassPlain2",
      "GrassPlain3", "GrassPlain3", "Plain1", "Plain1", "Plain1", "Plain2", "Plain3", "Plain3", "Plain2", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1",
      
      "Forest", "Forest", "Forest", "Forest", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Forest", "Grass1", "Grass1", "Grass1", "GrassPlain1",
      "GrassPlain2", "GrassPlain2", "GrassPlain3", "Plain1", "Plain1", "Plain1", "Plain2", "Plain2", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1",
      
      "Forest", "Forest", "Forest", "Forest", "Forest", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1", "Grass1",
      "GrassPlain1", "GrassPlain1", "GrassPlain2", "GrassPlain3", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1", "Plain1"
    )
  )
  
  game_state$world <- dplyr::mutate(
    game_state$world, 
    Colour_base = colours[Type],
    Colour_vis = dplyr::case_when(Seen ~ Colour_base, TRUE ~ "transparent")
  )
  
  game_state$world <- dplyr::left_join(
    game_state$world,
    data.frame(
      Longitude = c(26, 20, 29, 30, 12, 4, 7, 7, 2, 15, 23, 19, 15, 2, 8, 7, 7, 11, 29, 22),
      Latitude = c(22, 6, 11, 2, 4, 5, 13, 19, 28, 23, 26, 12, 2, 11, 10, 2, 29, 24, 29, 20),
      Location = c("Burned hamlet", "Caernarfon City", "Grave of Gelert", "Ogofau caves",
                   "Bridge to Yr Eryri", "The Wyddfa Mountain barrow", "N Bridge to camp",
                   "Conwy Castle", "Chirk Castle", "Powis Castle", "S Bridge to camp",
                   "Blacksmith", "Trader", "Ice location 1", "Ice location 2",
                   "Ice location 3", "Building location 1", "Building location 2",
                   "Starting farm", "Body of a soldier")
    ),
    by = c("Longitude", "Latitude")
  )
  
  # create player stats table
  game_state$player_stats <- tibble::tibble(
    Level      = 1,
    Experience = 0,
    Health     = 10,
    Armour     = 0,
    Dexterity  = 1,
    Strength   = 1,
    Agility    = 1,
    Luck       = 1,
    LevelUps   = 0,
    MaxHealth  = 10
  )
  
  # create combat table
  game_state$combat_status <- tibble::tibble(
    In_combat        = FALSE,
    Enemy            = NA_character_,
    Enemy_level      = NA_integer_,
    Enemy_health     = NA_integer_,
    Enemy_armour     = NA_integer_,
    Enemy_dexterity  = NA_integer_,
    Enemy_strength   = NA_integer_,
    Enemy_agility    = NA_integer_
  )
  
  # create enemy LUT
  game_state$enemy_lut <- tibble::tribble(
    ~Enemy            , ~Enemy_level, ~Enemy_health, ~Enemy_armour, ~Enemy_dexterity, ~Enemy_strength, ~Enemy_agility, ~Enemy_desc,
    "Mari Lwyd"       , NA_integer_ ,       5      ,       0      ,       1         ,       1       ,       1        , "The skeletal remains of a war horse killed in battle, animated and seeking revenge from its human masters.",
    "Gwyllgi"         , NA_integer_ ,       6      ,       0      ,       2         ,       2       ,       4        , "A fearsome black hound that prowls the plains and grasslands of Gwynedd, killing livestock and farmers alike.",
    "Gwrach"          , NA_integer_ ,       4      ,       0      ,       4         ,       2       ,       1        , "Gwrachs are vile and manipulative witches that pleasure from tormenting poor vulnerable souls.",
    "Draig"           , NA_integer_ ,       8      ,       1      ,       2         ,       4       ,       2        , "Revered almost as much as they are feared, Draigs are ferocious fire-breathing reptilians.",
    "Morgen"          , NA_integer_ ,       4      ,       0      ,       4         ,       2       ,       3        , "Beautiful and magical, Morgens often appear to weary soldiers from bodies of water, ready to pull their victim down to their doom.",
    "Blodyn Drwg"     , NA_integer_ ,       3      ,       0      ,       1         ,       1       ,       1        , "A poisonous and carnivorous plant of unknown origin.",
    "Llew Eira"       , NA_integer_ ,       7      ,       0      ,       2         ,       3       ,       1        , "A foul-tempered beast with thick fur, sharpened tusks, and a taste for weary hunters.",
    "Cawr"            , NA_integer_ ,       8      ,       1      ,       3         ,       4       ,       2        , "A giant made of flesh and wood that is very hardy and very territorial.",
    "Soldier - Pike"  , NA_integer_ ,       4      ,       0      ,       4         ,       3       ,       2        , "This soldier holds a pike, the end still wet with another's blood.",
    "Soldier - Club"  , NA_integer_ ,       4      ,       0      ,       5         ,       2       ,       3        , "This soldier wields a crude wooden club and grins at you, eager to use it.",
    "Soldier - Shield", NA_integer_ ,       3      ,       3      ,       2         ,       1       ,       1        , "Holding a sword and a shield, this soldier is well defended, and knows it.",
    "Afanc"           , NA_integer_ ,       5      ,       0      ,       1         ,       2       ,       4        , "A reptilian, mud-dwelling creature that spends its days waiting for someone to step too close.",
    "Llamhigyn Y Dwr" , NA_integer_ ,       4      ,       0      ,       2         ,       1       ,       5        , "A dainty yet malicious creature that dwells in swamps and drinks the blood of unwilling donors"
  )
  
  # create player inventory
  game_state$inventory <- list(
    "Gold" = 0, "Items" = c("Rusty sword", "Healing cawl", "Healing cawl")
  )
  
  # create xp-level table
  generate_xp_table <- function(levels = 45, base_xp = 50, growth_rate = 0.08) {
    xp_total <- numeric(levels)
    xp_total[1] <- 0  # Level 1 starts at 0 XP
    
    for (i in 2:levels) {
      xp_increase <- base_xp * (1 + growth_rate)^(i - 2)
      xp_total[i] <- xp_total[i - 1] + round(xp_increase)
    }
    
    xp_table <- data.frame(
      Level = 1:levels,
      Total_XP = xp_total
    )
    
    xp_table
  }
  
  game_state$xp_table <- generate_xp_table()
  
  # create quests tracker
  game_state$quests <- data.frame(
    Name = c("Liberate Gwynedd", "Missing daughter"),
    Description = c(
      "The Imperial commander and her army are in the North. I must defeat her and scatter her forces.",
      "A father in the Burned Hamlet begged you to find his daughter. She was last seen in the North-Western plains."
    ), 
    Status = c("Active", "Hidden"),
    Substatus = 0
  )
  
  # draw the map
  map()
}
