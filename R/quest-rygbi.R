RYGBI_DESCRIPTIONS <- c(
  Active = paste(
    "Tomos Jones at the burned hamlet wants me to recover his team's lost rygbi ball, to",
    "cheer the survivors up. He thinks it was left at the old pitch, a little way west of",
    "the hamlet."
  ),
  Complete = paste(
    "I returned the rygbi ball to Tomos Jones. The hamlet cheered, and he gave me the",
    "Ring of Iechyd da."
  )
)

RYGBI_TEXT <- list(
  meet = c(
    paste(
      "\nAs you pick your way through the ruins, a barrel-chested man in a scorched jersey",
      "hurries over, wiping soot from his hands. His nose has clearly been broken more than",
      "once, and his voice could fill a chapel."
    ),
    paste(
      "'Tomos Jones,' he says, gripping your hand. 'Captain of the hamlet's rygbi side,",
      "such as it is. Now, it's not unusual for a village to lose a match, Aeriaid. But this",
      "is the first time we've lost everything else too.'"
    ),
    paste(
      "'Look around you. Nobody sings any more. Nobody laughs. The gals and lads used to sing",
      "all the way home, win or lose, and now it's all spades and silence.'"
    ),
    paste(
      "'We left our ball behind at the old pitch when the raiders came, a way west of here.",
      "It's only a ball, I know. But if the hamlet could see it come home, it might remember",
      "what it's rebuilding for. Would you fetch it? I'd go myself, but they need me here.'"
    )
  ),
  reminder = list(
    paste(
      "'The old pitch,' says Tomos Jones, hopefully, as you pass. 'West of here, on the",
      "plain. A leather ball, about so big. You can't miss it.'"
    ),
    paste(
      "Tomos Jones looks up from stacking charred timbers. 'No ball yet? No hurry. It's",
      "not going anywhere. Unless the gwyllgi have taken a liking to it.'"
    )
  ),
  hand_over = c(
    paste(
      "You hold up the muddy ball. Tomos Jones stares at it for a long moment, and then",
      "his face crumples and splits into a grin. 'Well, I'll be.' He takes it in both",
      "hands as if it were a newborn."
    ),
    paste(
      "He gives a great whoop that rings across the ruins and punts the ball high into the",
      "air. Heads turn all over the hamlet. A child catches it, and shrieks with laughter,",
      "and then, for the first time since the raid, there is cheering."
    ),
    paste(
      "'I can't pay you,' says Tomos, when he can speak again, wiping his eyes. 'But take",
      "this. It was my grandfather's. 'Iechyd da,' it says, good health, the way we toast.",
      "He wore it to every match, and he lived to ninety-one. Wear it, Aeriaid, and may it",
      "keep you on your feet.'"
    )
  ),
  finished = paste(
    "On the edge of the hamlet, Tomos Jones is teaching a gaggle of children to pass the",
    "ball. He gives you a wave and a wink, and someone is humming."
  ),
  pitch_first = c(
    paste(
      "The old pitch is a flattened rectangle of plain, scorched in places, marked out by",
      "a line of white stones. One goalpost still stands. The other has been snapped in",
      "half and thrown into a ditch, and the grass is churned by hooves and boots."
    ),
    paste(
      "Something round is wedged in the mud of that ditch, behind the try line. You wade",
      "in and pull out a battered leather rygbi ball, caked in dirt but whole. You take it."
    )
  ),
  pitch_again = paste(
    "You return to the old pitch. The wind moves across the empty grass, and the single",
    "goalpost creaks. There is nothing more here."
  )
)

# Tomos Jones, at the burned hamlet, wants the hamlet team's lost rygbi ball
# back to lift the survivors' spirits. He only comes forward once the missing
# daughter quest is complete. The ball lies at the Abandoned pitch (a point of
# interest) and can be collected before the quest has begun. The reward is the
# Ring of Iechyd da.
RygbiQuest <- R6Class(
  "RygbiQuest",
  inherit = Quest,
  public = list(
    ball_found = FALSE,

    initialize = function() {
      super$initialize(
        "A ball for the hamlet",
        RYGBI_DESCRIPTIONS[["Active"]],
        status = "Hidden"
      )
    },

    on_enter = function(game, poi) {
      if (poi == "Abandoned pitch") private$visit_pitch(game)
      if (poi == "Burned hamlet") private$visit_hamlet(game)
      invisible(NULL)
    },

    to_list = function() {
      list(status = self$status, ball_found = self$ball_found)
    },

    restore = function(x) {
      super$restore(x)
      self$ball_found <- isTRUE(x$ball_found)
      if (self$status %in% names(RYGBI_DESCRIPTIONS)) {
        self$description <- RYGBI_DESCRIPTIONS[[self$status]]
      }
      invisible(self)
    }
  ),

  private = list(
    visit_pitch = function(game) {
      if (self$ball_found) {
        ui_story(RYGBI_TEXT$pitch_again)
        return(invisible(NULL))
      }
      self$ball_found <- TRUE
      game$player$add_item("Rygbi ball")
      ui_story(RYGBI_TEXT$pitch_first)
      ui_say("\n", ui_bold("Rygbi ball added to your pack"), ".")
    },

    visit_hamlet = function(game) {
      # Tomos waits until the missing daughter quest has been resolved.
      daughter <- game$quests[["Missing daughter"]]
      if (self$status == "Hidden" && !identical(daughter$status, "Complete")) {
        return(invisible(NULL))
      }

      text <- RYGBI_TEXT
      has_ball <- "Rygbi ball" %in% game$player$items

      switch(
        self$status,
        Hidden = {
          if (has_ball) {
            ui_story(text$meet[1:3])
            private$hand_over(game)
          } else {
            ui_story(text$meet)
            self$status <- "Active"
            ui_say("\n", quest_added_notice())
          }
        },
        Active = {
          if (has_ball) private$hand_over(game) else ui_story(pick(text$reminder))
        },
        Complete = ui_story(text$finished)
      )
    },

    hand_over = function(game) {
      player <- game$player
      ui_story(RYGBI_TEXT$hand_over)

      player$remove_item("Rygbi ball")
      player$add_item(RING_NAME)
      player$wear(RING_NAME)
      self$status      <- "Complete"
      self$description <- RYGBI_DESCRIPTIONS[["Complete"]]

      ui_say(
        "\n", ui_bold("Quest complete"), ". You have gained the ", ui_bold(RING_NAME),
        ", and put it on. It restores\n1 health for every 2 squares you travel.\nUse ",
        ui_bold("use_item()"), " to take it off or put it on again."
      )
    }
  )
)
