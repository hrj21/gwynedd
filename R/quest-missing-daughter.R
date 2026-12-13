MISSING_DAUGHTER_REWARD <- 50

MISSING_DAUGHTER_TEXT <- list(
  body_found = paste(
    "Under her shield lies the body of a young, dead soldier, surrounded by the foes she",
    "killed before she fell. She wears a simple locket around her neck. You decide her",
    "sacrifice entitles her to better than to be left to the mercy of the gwyllgi, so you",
    "give her a decent burial, taking the locket to return to her family."
  ),
  arrival = paste(
    "You stumble across a burned hamlet. There are many bodies piled high, and those who",
    "remain alive are busy digging through rubble and starting to rebuild what is left of",
    "their homes. You are approached by a man wrapped in a shawl, streaked with blood and",
    "dirt."
  ),
  request = paste(
    "'Unless my eyes deceive me, you are the Aeriaid', he said. 'Please, you must help me.",
    "My daughter is a soldier in your army, she was stationed just North-West of here. We",
    "have not heard from her since the battle. Please, you must find her for me, I beg of",
    "you!'"
  ),
  promise = paste(
    "'Many lives were lost, and I make no promises I can return her to you alive, but I",
    "will look for your daughter and return to you if I have news.'"
  ),
  reminder = c(
    "You are at the burned hamlet.",
    "'My daughter. Have you found her yet?' asks the man wrapped in a shawl.",
    "'No, but I have not yet given up my search.'"
  ),
  locket = c(
    paste(
      "'I have been to that part of the battlefield and found this locket on the body of a",
      "young soldier. She had slain many around her, but eventually fell in battle. I am",
      "so sorry.'"
    ),
    paste(
      "The man trembled. 'Thank you. I have nothing left now. This gold was for the bakery",
      "she would start when she returned. I have no need for it now. Take it and use it to",
      "make the bastards pay.'"
    )
  ),
  mourning = paste(
    "You are at the burned hamlet. The man wrapped in a shawl is looking at the open",
    "locket, silently weeping."
  )
)

# A father at the burned hamlet asks the player to find his daughter, whose
# body lies elsewhere on the map. Both locations are POIs from pois.csv.
MissingDaughterQuest <- R6Class(
  "MissingDaughterQuest",
  inherit = Quest,
  public = list(
    locket_found = FALSE,

    initialize = function() {
      super$initialize(
        "Missing daughter",
        paste(
          "A father in the Burned Hamlet begged you to find his daughter.",
          "She was last seen in the North-Western plains."
        ),
        status = "Hidden"
      )
    },

    on_enter = function(game, poi) {
      if (poi == "Body of a soldier") private$find_body(game)
      if (poi == "Burned hamlet") private$visit_hamlet(game)
      invisible(NULL)
    },

    to_list = function() {
      list(status = self$status, locket_found = self$locket_found)
    },

    restore = function(x) {
      super$restore(x)
      self$locket_found <- isTRUE(x$locket_found)
      invisible(self)
    }
  ),

  private = list(
    find_body = function(game) {
      if (self$locket_found) return(invisible(NULL))
      self$locket_found <- TRUE
      game$player$add_item("Locket")
      ui_story(MISSING_DAUGHTER_TEXT$body_found)
      ui_say("\n", ui_bold("Locket added to your pack"), ".")
    },

    visit_hamlet = function(game) {
      text <- MISSING_DAUGHTER_TEXT
      switch(
        self$status,
        Hidden = {
          if (self$locket_found) {
            ui_story(text$arrival, text$request, text$locket)
            private$complete(game)
          } else {
            ui_story(text$arrival, text$request, text$promise, quest_added_notice())
            self$status <- "Active"
          }
        },
        Active = {
          if (self$locket_found) {
            ui_story(text$locket)
            private$complete(game)
          } else {
            ui_story(text$reminder)
          }
        },
        Complete = ui_story(text$mourning)
      )
    },

    complete = function(game) {
      # Saves from before the locket was an item won't have it in the pack.
      if ("Locket" %in% game$player$items) game$player$remove_item("Locket")
      ui_say("\n", quest_complete_notice(MISSING_DAUGHTER_REWARD))
      self$status <- "Complete"
      game$player$add_gold(MISSING_DAUGHTER_REWARD)
    }
  )
)
