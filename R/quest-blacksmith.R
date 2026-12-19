BRONZE_SWORD_COST <- 100
IRON_ARMOUR_COST  <- 200

BLACKSMITH_DESCRIPTIONS <- c(
  copper = paste(
    "The blacksmith will forge me a bronze sword for",
    BRONZE_SWORD_COST,
    "gold if I bring him a copper ingot from Copperopolis."
  ),
  iron = paste(
    "The blacksmith will forge me iron armour for ",
    IRON_ARMOUR_COST,
    " gold if I bring him an iron ingot from Talbot Port."
  ),
  done = "The blacksmith has forged me a bronze sword and iron armour."
)

BLACKSMITH_TEXT <- list(
  greeting = paste(
    "Hammering rings out from a forge beside the road, its chimney thick with smoke. A",
    "broad-shouldered smith looks you up and down, and then at the rusty sword at your hip."
  ),
  copper_offer = paste(
    "'You'll not liberate Gwynedd with that,' he says. 'I can forge you a bronze sword,",
    "but I've no copper left. Bring me an ingot from Copperopolis, and", BRONZE_SWORD_COST, "gold for",
    "the work, and she's yours.'"
  ),
  copper_reminder = paste(
    "'Any luck?' asks the smith, over the ring of his hammer. 'A copper ingot from",
    "Copperopolis, and", BRONZE_SWORD_COST, "gold. Then we'll talk about a proper sword.'"
  ),
  copper_need_gold = paste(
    "The smith turns the copper ingot over in his hands and nods. 'Good metal. But my",
    "work costs", BRONZE_SWORD_COST, "gold, and I'll not do it for less. Come back when you can pay.'"
  ),
  sword_forged = paste(
    "The smith melts the copper and tin down in a roaring fire, pours it into a mould,",
    "and hammers the blade until it sings. He plunges it hissing into the water barrel",
    "and hands it to you, hilt first. 'Bronze. Not pretty, but it'll bite.' You leave",
    "the rusty sword on his bench."
  ),
  iron_offer = paste(
    "He eyes your chest. 'Now for the rest of you. I can make iron armour, if you can",
    "bring me an ingot from Talbot Port. They say the harbour was razed, but there's",
    "iron in the wreckage if you can find it.", IRON_ARMOUR_COST, "gold for the work.'"
  ),
  iron_reminder = paste(
    "'Iron from Talbot Port,' the smith says, without looking up. '", IRON_ARMOUR_COST, "gold. Bring it,",
    "and I'll make you something that turns a pike.'"
  ),
  iron_need_gold = paste(
    "The smith hefts the iron ingot and grunts. 'That'll do nicely. But it's", IRON_ARMOUR_COST, "gold",
    "for the armour. Come back when you've got it.'"
  ),
  armour_forged = paste(
    "The smith works through the night. By dawn he has hammered plate after plate, and",
    "he buckles the iron armour onto you himself, tugging each strap tight. 'There. You",
    "look like a commander. Now go and act like one.'"
  ),
  finished = paste(
    "The smith nods to you as you pass, and goes back to his hammering. 'Still wearing",
    "it, I see. Good.'"
  )
)

INGOT_SITES <- list(
  "Copperopolis" = list(
    item = "Copper ingot",
    flag = "copper_found",
    first = c(
      paste(
        "Copperopolis is silent. The gates hang from their hinges and the great smelters",
        "stand cold, split open by Imperial hammers. Miners lie where they fell among",
        "the slag, and the air still stinks of smoke."
      ),
      paste(
        "Beneath a collapsed workbench in the ruined foundry, wrapped in a scorched",
        "cloth, you find a single bar of copper the raiders overlooked. You take it."
      )
    ),
    again = paste(
      "You return to the ruins of Copperopolis. Only the crows remain, picking over",
      "what the raiders left behind."
    )
  ),
  "Talbot Port" = list(
    item = "Iron ingot",
    flag = "iron_found",
    first = c(
      paste(
        "Talbot Port burns still. Ships lie shattered at their moorings, their masts",
        "snapped, and the quays are strewn with the dead. The warehouses have been",
        "gutted and the stench of smoke and brine hangs over everything."
      ),
      paste(
        "In the shallows by a broken crane you spot a cargo crate that has split open,",
        "its cargo of iron scattered across the silt. You wade in and haul out an",
        "ingot. You take it."
      )
    ),
    again = paste(
      "You return to the wreck of Talbot Port. The tide slaps at the broken hulls, and",
      "there is nothing more here worth taking."
    )
  )
)

# The blacksmith will forge a bronze sword and then iron
# armour, if the player brings him ingots from two raided towns. The ingots can
# be collected before the quest has been started.
BlacksmithQuest <- R6Class(
  "BlacksmithQuest",
  inherit = Quest,
  public = list(
    # "copper" (waiting on the sword), "iron" (waiting on the armour) or "done"
    stage        = "copper",
    copper_found = FALSE,
    iron_found   = FALSE,

    initialize = function() {
      super$initialize(
        "The blacksmith's commission",
        BLACKSMITH_DESCRIPTIONS[["copper"]],
        status = "Hidden"
      )
    },

    on_enter = function(game, poi) {
      if (poi %in% names(INGOT_SITES)) private$visit_site(game, INGOT_SITES[[poi]])
      if (poi == "Blacksmith") private$visit_smith(game)
      invisible(NULL)
    },

    to_list = function() {
      list(
        status       = self$status,
        stage        = self$stage,
        copper_found = self$copper_found,
        iron_found   = self$iron_found
      )
    },

    restore = function(x) {
      super$restore(x)
      self$stage        <- if (is.null(x$stage)) "copper" else x$stage
      self$copper_found <- isTRUE(x$copper_found)
      self$iron_found   <- isTRUE(x$iron_found)
      self$description  <- BLACKSMITH_DESCRIPTIONS[[self$stage]]
      invisible(self)
    }
  ),

  private = list(
    # Ingots can be collected whether or not the quest has begun.
    visit_site = function(game, site) {
      if (self[[site$flag]]) {
        ui_story(site$again)
        return(invisible(NULL))
      }
      self[[site$flag]] <- TRUE
      game$player$add_item(site$item)
      ui_story(site$first)
      ui_say("\n", ui_bold(paste(site$item, "added to your pack")), ".")
    },

    visit_smith = function(game) {
      text <- BLACKSMITH_TEXT
      if (self$status == "Complete") {
        ui_story(text$finished)
        return(invisible(NULL))
      }

      # Say nothing extra if what the smith needs was just explained.
      explained <- FALSE
      if (self$status == "Hidden") {
        ui_story(text$greeting, text$copper_offer, quest_added_notice())
        self$status <- "Active"
        explained <- TRUE
      }

      if (self$stage == "copper") {
        if (!private$forge_sword(game, explained)) return(invisible(NULL))
        explained <- TRUE
      }
      private$forge_armour(game, explained)
    },

    # Returns TRUE if the sword was forged.
    forge_sword = function(game, explained) {
      player <- game$player
      text   <- BLACKSMITH_TEXT

      if (!"Copper ingot" %in% player$items) {
        if (!explained) ui_story(text$copper_reminder)
        return(FALSE)
      }
      if (player$gold < BRONZE_SWORD_COST) {
        ui_story(text$copper_need_gold)
        return(FALSE)
      }

      player$spend_gold(BRONZE_SWORD_COST)
      player$remove_item("Copper ingot")
      if ("Rusty sword" %in% player$items) player$remove_item("Rusty sword")
      player$add_item("Bronze sword")
      self$stage       <- "iron"
      self$description <- BLACKSMITH_DESCRIPTIONS[["iron"]]

      ui_story(text$sword_forged, text$iron_offer)
      ui_say(
        "\n", ui_bold("Bronze sword acquired"), ". You paid ", BRONZE_SWORD_COST,
        " gold. Your attacks now do more damage."
      )
      TRUE
    },

    forge_armour = function(game, explained) {
      player <- game$player
      text   <- BLACKSMITH_TEXT

      if (!"Iron ingot" %in% player$items) {
        if (!explained) ui_story(text$iron_reminder)
        return(invisible(NULL))
      }
      if (player$gold < IRON_ARMOUR_COST) {
        ui_story(text$iron_need_gold)
        return(invisible(NULL))
      }

      player$spend_gold(IRON_ARMOUR_COST)
      player$remove_item("Iron ingot")
      player$add_item("Iron armour")
      self$stage       <- "done"
      self$status      <- "Complete"
      self$description <- BLACKSMITH_DESCRIPTIONS[["done"]]

      ui_story(text$armour_forged)
      ui_say(
        "\n", ui_bold("Quest complete"), ". You paid ", IRON_ARMOUR_COST,
        " gold and gained ", ui_bold("iron armour"), ". Use ", ui_bold("quests()"),
        " to review your quests."
      )
    }
  )
)
