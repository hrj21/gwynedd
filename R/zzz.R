.onAttach <- function(libname, pkgname) {
  
  
  style <- sample(1:4, 1)
  
  if(style == 1) {
    packageStartupMessage(
      "
    _____    ___       ___  __      __     __      _    _____   ______     ______    
   / ___ \\  (  (       )  ) ) \\    / (    /  \\    / )  / ___/  (_  __ \\   (_  __ \\   
  / /   \\_)  \\  \\  _  /  /   \\ \\  / /    / /\\ \\  / /  ( (__      ) ) \\ \\    ) ) \\ \\  
 ( (  ____    \\  \\/ \\/  /     \\ \\/ /     ) ) ) ) ) )   ) __)    ( (   ) )  ( (   ) ) 
 ( ( (__  )    )   _   (       \\  /     ( ( ( ( ( (   ( (        ) )  ) )   ) )  ) ) 
  \\ \\__/ /     \\  ( )  /        )(      / /  \\ \\/ /    \\ \\___   / /__/ /   / /__/ /  
   \\____/       \\_/ \\_/        /__\\    (_/    \\__/      \\____\\ (______/   (______/  
"
    )
  }
  
  if(style == 2) {
    packageStartupMessage(
      "
   ▄██████▄   ▄█     █▄  ▄██   ▄   ███▄▄▄▄      ▄████████ ████████▄  ████████▄  
  ███    ███ ███     ███ ███   ██▄ ███▀▀▀██▄   ███    ███ ███   ▀███ ███   ▀███ 
  ███    █▀  ███     ███ ███▄▄▄███ ███   ███   ███    █▀  ███    ███ ███    ███ 
 ▄███        ███     ███ ▀▀▀▀▀▀███ ███   ███  ▄███▄▄▄     ███    ███ ███    ███ 
▀▀███ ████▄  ███     ███ ▄██   ███ ███   ███ ▀▀███▀▀▀     ███    ███ ███    ███ 
  ███    ███ ███     ███ ███   ███ ███   ███   ███    █▄  ███    ███ ███    ███ 
  ███    ███ ███ ▄█▄ ███ ███   ███ ███   ███   ███    ███ ███   ▄███ ███   ▄███ 
  ████████▀   ▀███▀███▀   ▀█████▀   ▀█   █▀    ██████████ ████████▀  ████████▀ 
"
    )
  }
  
  if(style == 3) {
    packageStartupMessage(
      "
 _______                    _        _______  ______   ______  
(  ____ \\|\\     /||\\     /|( (    /|(  ____ \\(  __  \\ (  __  \\ 
| (    \\/| )   ( |( \\   / )|  \\  ( || (    \\/| (  \\  )| (  \\  )
| |      | | _ | | \\ (_) / |   \\ | || (__    | |   ) || |   ) |
| | ____ | |( )| |  \\   /  | (\\ \\) ||  __)   | |   | || |   | |
| | \\_  )| || || |   ) (   | | \\   || (      | |   ) || |   ) |
| (___) || () () |   | |   | )  \\  || (____/\\| (__/  )| (__/  )
(_______)(_______)   \\_/   |/    )_)(_______/(______/ (______/  
"
    )
  }
  
  if(style == 4) {
    packageStartupMessage(
      "
 _____                                    _      _ 
|  __ \\                                  | |    | |
| |  \\/__      __ _   _  _ __    ___   __| |  __| |
| | __ \\\\ \\ /\\ / /| | | || '_ \\  / _ \\ / _` | / _` |
| |_\\ \\ \\ V  V / | |_| || | | ||  __/| (_| || (_| |
 \\____/  \\_/\\_/   \\__, ||_| |_| \\___| \\__,_| \\__,_|
                   __/ |                           
                  |___/  
"
    )
  }

  packageStartupMessage(
    crayon::bold(crayon::cyan(
    "\"In the twilight of the Age of Stone, when the mountains still whispered\n",
    "the names of old gods, and the forests harbored secrets older than flame,\n",
    "there lay a wild and wondrous land — Gwynedd.\""
  )) 
  )
  
  packageStartupMessage(
    "\nFor centuries, the people of Gwynedd have thrived in harmony with the land, 
sheltered beneath the granite peaks of the Caerwyn Range and the shadowy eaves 
of the Elderglen Forest. Here, druids chant beneath standing stones, draigs 
wheel above windswept cliffs, and ancient beasts sleep restlessly beneath the hills.
    
But peace is now a memory.
    
Across the Severne River, the crimson banners of the Imperial capital rise 
like blood in the dawn mist. Driven by hunger for power and the unquenchable 
thirst for magic, the Empire has launched a relentless siege. They came with 
steel, fire, and machines of war — overwhelming the borderlands, burning 
sacred groves, enslaving the tribes of the lowlands.
  
Worse still, their march has awakened darker things — forgotten creatures 
once bound by druidic seals now roam unchecked, drawn by war and the 
scent of fear.
    
You are the Aeriaid, heir to Gwynedd and commander of its army. The people look
to you as their last hope. Will you lead them to victory, or preside over the final
days of this once great land?"
  )
  
  packageStartupMessage(
    paste0(
      "\nUse ", crayon::bold("new_game()"), " to begin your adventure, or ",
      crayon::bold("load_game()"), " to continue one in progress."
    )
  )

}
