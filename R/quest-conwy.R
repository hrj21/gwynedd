CONWY_BRIBE <- 500

CONWY_TEXT <- list(
  guards_first = c(
    paste(
      "The road ends at the great gate of Conwy Castle. Two guards in lacquered helms step",
      "forward and cross their halberds before you."
    ),
    paste(
      "'Halt. By order of the commander, this castle is sealed. The gate opens to no one",
      "while her champions hold the outer castles: the Shield of Chirk and the Pike of",
      "Powis. As long as both stand, the gate stays shut.'"
    ),
    "The second guard laughs. 'Not that you could beat either. Go on, try. We'll bring flowers.'"
  ),
  guards_again = list(
    "'Still here?' says the older guard, not moving his halberd an inch.",
    "'Run along,' says the younger guard. 'You'll be needing a champion's head to knock.'"
  ),
  one_champion_left = "'One down,' mutters a guard, sourly. '%s still stands. The gate stays shut.'",
  chirk_intro = c(
    paste(
      "Chirk Castle's portcullis is open, and in the middle of the empty courtyard waits a",
      "single soldier in plate far heavier than any you have seen, a great shield propped",
      "before him. He hammers its boss with the flat of his sword in greeting."
    ),
    paste(
      "'The commander said to expect you,' he booms. 'I am the Shield of Chirk. No blade has",
      "gone through me yet. Come and be the first.'"
    )
  ),
  chirk_champion = paste(
    "A towering soldier, the Shield of Chirk, has been tempered by years of war. The",
    "commander picked him to keep the way to Conwy closed."
  ),
  chirk_victory = c(
    paste(
      "The Shield of Chirk sinks to one knee, and then topples. The great shield rolls from",
      "his arm and spins on the flagstones until it lies still."
    ),
    "Somewhere to the north, you feel the seal on Conwy's gate weaken."
  ),
  powis_intro = c(
    paste(
      "On the terrace above Powis Castle's gate stands a lean soldier with a pike twice his own",
      "height, its point glittering. He does not move until you are within reach, and then he",
      "is suddenly everywhere."
    ),
    paste(
      "'The Pike of Powis,' he says softly. 'I was told you would come. I was told you would be",
      "taller.'"
    )
  ),
  powis_champion = paste(
    "A lean, quick soldier, the Pike of Powis, with a long weapon that never seems to miss.",
    "The commander picked him to keep the way to Conwy closed."
  ),
  powis_victory = c(
    paste(
      "The Pike of Powis staggers, and his pike clatters from his hands down the terrace",
      "steps, ringing on every one. He sits down heavily, looking surprised."
    ),
    "Somewhere to the north, you feel the seal on Conwy's gate weaken."
  ),
  champion_quiet = "The castle is quiet now. The courtyard is empty, and the banner droops.",
  both_down = paste(
    "Both champions have fallen. Return to Conwy Castle, and see what the guards at the",
    "gate have to say."
  ),
  bribe_offer = c(
    paste(
      "The guards at Conwy stare past you, at the empty road, and then at you. The older one",
      "lowers his halberd by a hand's breadth."
    ),
    paste(
      "'Both of them,' he says. 'Well, well. The gate is still sealed, mind, and the commander",
      "will have our heads if it opens. But a guard's pay is mean these days, and the",
      "commander's temper is meaner. Five hundred gold, Aeriaid, and we find that we've gone",
      "deaf and blind for an hour.'"
    )
  ),
  bribe_no_gold = "You have %d gold. 'Five hundred,' says the guard. 'Not a coin less. Come back when you can pay.'",
  bribe_declined = "'Suit yourself,' says the guard, and puts his halberd back across the gate.",
  bribe_paid = paste(
    "The older guard weighs the purse in his palm, nods once, and the two of them step aside.",
    "The great gate swings open with a groan. 'We saw nothing,' he mutters. 'And we are not",
    "coming in after you.'"
  ),
  commander_first = c(
    paste(
      "You walk the length of the great hall, past cold braziers and tapestries of Imperial",
      "victories, to where a tall woman in black plate stands over a table of maps. A war",
      "hammer rests against it. You know that hammer. You have felt it."
    ),
    paste(
      "'The Aeriaid,' she says, without turning. 'I wondered if you would crawl back. I hit you",
      "hard enough, at the battle, to be sure. Your people are digging your grave still, I",
      "imagine.'"
    ),
    paste(
      "She turns. Her eyes are very calm. 'Gwynedd is mine, little commander. Your champions",
      "are dead, your guards are bought, and half your people kneel to me out of sheer",
      "exhaustion. You could still turn and run. I would even let you.' She lifts the hammer.",
      "'But you won't. So come. Let us finish what we started.'"
    )
  ),
  commander_again = paste(
    "'Back again?' says the Imperial commander, rolling her shoulders. She is whole and",
    "unhurt once more, and smiling. 'Good. I was getting bored.'"
  ),
  commander_fled = paste(
    "You tear yourself away and stumble back through the great gate. The guards slam it",
    "shut behind you. From behind the wood, you hear her laugh. 'Rest, Aeriaid. Come back.",
    "I will be here, and I will be well.'"
  ),
  commander_death = c(
    paste(
      "The Imperial commander staggers, and the war hammer slips from her fingers and",
      "crashes onto the flagstones. She sinks against the map table, and for the first time",
      "her eyes are not calm."
    ),
    paste(
      "'Well struck,' she says, and coughs. 'So it ends here, in my own hall, and not on a",
      "field. I had thought to be remembered, you know. Instead I find myself thinking about",
      "snow, and home.' Her head bows. The hall is very quiet."
    ),
    paste(
      "Outside, a horn sounds, and then another. From the highest tower the Imperial banner",
      "is hauled down. In the camp below, soldiers lay down their spears, and one by one they",
      "begin to walk east."
    )
  ),
  victory = "The Imperial commander is dead and her army scatters. You have liberated Gwynedd.",
  finished = paste(
    "The great hall of Conwy Castle is empty now. A war hammer lies on the flagstones, and the",
    "wind moves the tapestries."
  )
)

CONWY_LOG <- list(
  champions = paste(
    "The guards at Conwy Castle will not open the gate while the commander's two champions",
    "live: the Shield of Chirk at Chirk Castle, and the Pike of Powis at Powis Castle."
  ),
  bribe = paste(
    "Both champions are dead. The guards at Conwy Castle will let me in for", CONWY_BRIBE, "gold."
  ),
  commander = paste(
    "The guards have been bribed. I must enter Conwy Castle and face the Imperial commander."
  ),
  complete = "I defeated the Imperial commander at Conwy Castle. Her army has scattered.",
  liberate = paste(
    "I defeated the Imperial commander at Conwy Castle. Her army has scattered, and Gwynedd",
    "is free."
  )
)

# The campaign against the Imperial commander in Conwy Castle.
#
# Conwy Castle cannot be entered at first. Trying to enter starts this quest:
# the commander's two champions, a Shield at Chirk Castle and a Pike at Powis
# Castle, must be beaten first. Then the guards must be bribed with 500 gold,
# after which the player faces the commander. Killing her completes the
# "Liberate Gwynedd" quest. The commander is created afresh for every fight, so
# a player who flees finds her back at full strength.
ConwySiege <- R6Class(
  "ConwySiege",
  inherit = Quest,
  public = list(
    shield_defeated    = FALSE,
    pike_defeated      = FALSE,
    bribed             = FALSE,
    commander_met      = FALSE,
    commander_defeated = FALSE,

    initialize = function() {
      super$initialize("Storm Conwy Castle", CONWY_LOG$champions, status = "Hidden")
    },

    champions_defeated = function() {
      self$shield_defeated && self$pike_defeated
    },

    # Conwy Castle itself is closed until the player has paid the guards.
    before_move = function(game, from, to) {
      if (!private$is_poi(game, to, "Conwy Castle")) return(TRUE)
      if (self$commander_defeated) return(TRUE)

      if (self$status == "Hidden") {
        self$status <- "Active"
        self$describe()
        ui_story(CONWY_TEXT$guards_first)
        ui_say("\n", quest_added_notice())
        return(FALSE)
      }

      if (!self$champions_defeated()) {
        ui_story(private$remaining_champions_text())
        return(FALSE)
      }

      if (!self$bribed && !private$offer_bribe(game)) return(FALSE)

      private$approach <- as.integer(from)
      TRUE
    },

    on_enter = function(game, poi) {
      if (self$status != "Active") return(invisible(NULL))

      switch(
        poi,
        "Chirk Castle"  = private$champion(game, "Soldier - Shield", "shield_defeated",
                                           CONWY_TEXT$chirk_intro, CONWY_TEXT$chirk_champion,
                                           CONWY_TEXT$chirk_victory),
        "Powis Castle"  = private$champion(game, "Soldier - Pike", "pike_defeated",
                                           CONWY_TEXT$powis_intro, CONWY_TEXT$powis_champion,
                                           CONWY_TEXT$powis_victory),
        "Conwy Castle"  = if (self$bribed) private$face_commander(game)
      )
      invisible(NULL)
    },

    describe = function() {
      self$description <- if (self$status == "Complete") {
        CONWY_LOG$complete
      } else if (!self$champions_defeated()) {
        paste0(
          CONWY_LOG$champions, " Defeated so far: ",
          c("none", "one", "both")[sum(self$shield_defeated, self$pike_defeated) + 1L], "."
        )
      } else if (!self$bribed) {
        CONWY_LOG$bribe
      } else {
        CONWY_LOG$commander
      }
      invisible(self)
    },

    to_list = function() {
      list(
        status             = self$status,
        shield_defeated    = self$shield_defeated,
        pike_defeated      = self$pike_defeated,
        bribed             = self$bribed,
        commander_met      = self$commander_met,
        commander_defeated = self$commander_defeated
      )
    },

    restore = function(x) {
      super$restore(x)
      self$shield_defeated    <- isTRUE(x$shield_defeated)
      self$pike_defeated      <- isTRUE(x$pike_defeated)
      self$bribed             <- isTRUE(x$bribed)
      self$commander_met      <- isTRUE(x$commander_met)
      self$commander_defeated <- isTRUE(x$commander_defeated)
      self$describe()
      invisible(self)
    }
  ),

  private = list(
    approach = NULL, # the tile the player approached Conwy from

    is_poi = function(game, position, poi) {
      identical(game$world$tile(position[[1L]], position[[2L]])$poi, poi)
    },

    remaining_champions_text = function() {
      if (self$shield_defeated || self$pike_defeated) {
        left <- if (self$shield_defeated) "The Pike of Powis" else "The Shield of Chirk"
        sprintf(CONWY_TEXT$one_champion_left, left)
      } else {
        pick(CONWY_TEXT$guards_again)
      }
    },

    # TRUE if the guards were paid.
    offer_bribe = function(game) {
      player <- game$player
      ui_story(CONWY_TEXT$bribe_offer)

      if (player$gold < CONWY_BRIBE) {
        ui_say(sprintf(CONWY_TEXT$bribe_no_gold, as.integer(player$gold)))
        return(FALSE)
      }

      choice <- ui_menu(
        c(paste("Pay the guards", CONWY_BRIBE, "gold"), "Not now"),
        title = paste0("Bribe the guards? You have ", player$gold, " gold:")
      )
      if (choice != 1L) {
        ui_story(CONWY_TEXT$bribe_declined)
        return(FALSE)
      }

      player$spend_gold(CONWY_BRIBE)
      self$bribed <- TRUE
      self$describe()
      ui_story(CONWY_TEXT$bribe_paid)
      TRUE
    },

    champion = function(game, enemy_name, flag, intro, description, victory) {
      if (self[[flag]]) {
        ui_story(CONWY_TEXT$champion_quiet)
        return(invisible(NULL))
      }

      ui_story(intro)
      enemy <- champion_enemy(enemy_name, game$player$level, description)
      outcome <- game$fight(enemy)
      if (!identical(outcome, "victory")) return(invisible(NULL))

      self[[flag]] <- TRUE
      self$describe()
      ui_story(victory)
      if (self$champions_defeated()) ui_say("\n", CONWY_TEXT$both_down)
      invisible(NULL)
    },

    face_commander = function(game) {
      if (self$commander_defeated) return(invisible(NULL))

      ui_story(if (self$commander_met) CONWY_TEXT$commander_again else CONWY_TEXT$commander_first)
      self$commander_met <- TRUE

      outcome <- game$fight(commander_enemy())

      if (identical(outcome, "victory")) {
        private$liberate(game)
      } else if (identical(outcome, "fled") && !is.null(private$approach)) {
        # the guards shut the gate behind a fleeing player
        game$world$move_to(private$approach[[1L]], private$approach[[2L]])
        ui_story(CONWY_TEXT$commander_fled)
      }
      invisible(NULL)
    },

    liberate = function(game) {
      self$commander_defeated <- TRUE
      self$status <- "Complete"
      self$describe()
      ui_story(CONWY_TEXT$commander_death)

      liberate <- game$quests[["Liberate Gwynedd"]]
      if (!is.null(liberate)) {
        liberate$status      <- "Complete"
        liberate$description <- CONWY_LOG$liberate
      }
      ui_say("\n", ui_bold("VICTORY"), "\n", CONWY_TEXT$victory)
    }
  )
)
