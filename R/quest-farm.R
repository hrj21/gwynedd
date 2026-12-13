FARM_TEXT <- list(
  healed = list(
    paste(
      "The farmers sit you by the fire and press a steaming bowl of cawl into your hands,",
      "and for an hour no one speaks of the war. When you rise, the aches are gone and your",
      "wounds are clean and bound."
    ),
    paste(
      "You sleep in the loft, in clean straw, with the sound of the animals below. You wake",
      "at dawn to the smell of bread, and find your strength restored."
    ),
    paste(
      "One of the farmers rebinds your bandages with a gentle hand while the other fetches",
      "mead. 'Rest a while, Aeriaid,' he says. 'Gwynedd will wait for an hour or two.'"
    )
  ),
  already_well = paste(
    "You warm your hands at the hearth. There is nothing to mend today, but the farmers",
    "press a bowl of cawl on you anyway. 'You look thin,' they say, and will not be argued",
    "with."
  )
)

# The farm where the story begins. Each visit is a chance to rest: the player
# is fully healed. The scene-setting text is the farm's description in pois.csv.
FarmRest <- R6Class(
  "FarmRest",
  inherit = Quest,
  public = list(
    initialize = function() {
      super$initialize("The farm", "A safe place to rest.", status = "Hidden")
    },

    # A place of rest, not a quest the player needs to track.
    is_visible = function() FALSE,

    on_enter = function(game, poi) {
      if (poi != "Starting farm") return(invisible(NULL))

      player <- game$player
      restored <- player$heal(player$max_health)
      if (restored > 0) {
        ui_story(pick(FARM_TEXT$healed))
        ui_say("\n", ui_bold("Health fully restored"), " (+", restored, ").")
      } else {
        ui_story(FARM_TEXT$already_well)
      }
      invisible(NULL)
    }
  )
)
