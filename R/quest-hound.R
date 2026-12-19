HOUND_REWARD_GOLD  <- 20
HOUND_REWARD_CAWLS <- 2L

HOUND_DESCRIPTIONS <- c(
  Active = paste(
    "A grieving gentleman in a Caernarfon tafern has asked me to leave a bone on the",
    "grave of his hound, Gelert, and then return to tell him it is done."
  ),
  Complete = paste(
    "I left the bone on Gelert's grave. The gentleman in the Caernarfon tafern rewarded",
    "me with gold, healing cawl, a potion of weldfawr and his Ring of the Crachach."
  )
)

HOUND_TEXT <- list(
  tafern = paste(
    "The tafern is packed with refugees nursing thin ale, but one corner table has been",
    "left empty around a man in a fine velvet coat gone stiff with mud. He sits slumped",
    "over an empty tankard, and as you pass he looks up, bleary-eyed, and catches your",
    "sleeve."
  ),
  greeting = paste(
    "'You are the Aeriaid,' he says thickly. 'Sit. Let a man who has lost most of what he",
    "had buy a drink for the one who might win it back.'"
  ),
  story = c(
    paste(
      "'Before the war I had a hound. A great grey deerhound, the finest I ever hunted",
      "with. I named him Gelert. One day, I left Gelert with my son while I went out",
      "on a hunt. I came home to find the cradle overturned and blood on the dog's muzzle,",
      "and so I struck the hound down. Only then did I hear my son crying beneath the cradle,",
      "beside a dead wolf Gelert had slain in his role as protector.'"
    ),
    paste(
      "'I buried him and gave him a grave befitting any noble. And now the",
      "roads are full of draig and gwyllgi, and I cannot go, and every night I drink so",
      "that I need not remember that I have not.'"
    )
  ),
  request = paste(
    "He fumbles in his coat and presses a large, well-gnawed bone into your hand. 'It was",
    "his favourite. Please. Leave it on his grave for me.'"
  ),
  reminder = paste(
    "'The grave of Gelert,' the man says, not looking up from his tankard. 'The bone is",
    "all I ask. Forgive an old fool.'"
  ),
  grave = c(
    "You kneel and lay the bone on the stones. 'Rest well, old friend.'"
  ),
  grave_again = "The bone still lies where you left it, white against the grey stones.",
  reward = c(
    paste(
      "You tell the man that the bone lies on his hound's grave. He is silent for a long",
      "moment, and then a breath goes out of him that sounds as if he had been holding it",
      "for a year. 'Thank you,' he says. 'Thank you.'"
    ),
    paste(
      "He presses a purse into your hand, and two bowls of cawl wrapped in cloth, and",
      "then a small stoppered vial of milky blue liquid. 'Weldfawr. A druid sold it to",
      "me, so that I might find my way to the grave. I never dared use it. It shows you",
      "the land for miles about. Use it better than I would have.'"
    ),
    paste(
      "Last, he twists a heavy gold ring with a garnet the size of a pea from his finger.",
      "'And this. The crachach wear them at court, to be noticed, and I was noticed,",
      "once. It is of no use to a man in a tafern. It is magic, they say, and it likes to",
      "see its wearer on the move. Go and be noticed, Aeriaid. Win.'"
    )
  ),
  finished = paste(
    "In the corner, the man in the velvet coat raises his tankard to you. He looks",
    "less sad than before, and a little drunk."
  )
)

# A grieving gentleman in the Caernarfon tafern asks the player to leave a bone
# on the grave of his hound, Gelert. Both places are POIs from pois.csv.
HoundGraveQuest <- R6Class(
  "HoundGraveQuest",
  inherit = Quest,
  public = list(
    bone_left = FALSE,

    initialize = function() {
      super$initialize(
        "A bone for Gelert",
        HOUND_DESCRIPTIONS[["Active"]],
        status = "Hidden"
      )
    },

    on_enter = function(game, poi) {
      if (poi == "Caernarfon City") private$visit_tafern(game)
      if (poi == "Grave of Gelert") private$visit_grave(game)
      invisible(NULL)
    },

    to_list = function() {
      list(status = self$status, bone_left = self$bone_left)
    },

    restore = function(x) {
      super$restore(x)
      self$bone_left <- isTRUE(x$bone_left)
      if (self$status %in% names(HOUND_DESCRIPTIONS)) {
        self$description <- HOUND_DESCRIPTIONS[[self$status]]
      }
      invisible(self)
    }
  ),

  private = list(
    visit_tafern = function(game) {
      text <- HOUND_TEXT
      switch(
        self$status,
        Hidden = {
          game$player$add_item("Bone")
          self$status <- "Active"
          ui_story(text$tafern, text$greeting, text$story, text$request)
          ui_say("\n", quest_added_notice(), " ", ui_bold("Bone added to your pack\n"), ".")
        },
        Active = {
          if (self$bone_left) {
            private$reward(game)
          } else {
            ui_story(text$reminder)
          }
        },
        Complete = ui_story(text$finished)
      )
    },

    visit_grave = function(game) {
      if (self$status != "Active") return(invisible(NULL))
      if (self$bone_left) {
        ui_story(HOUND_TEXT$grave_again)
        return(invisible(NULL))
      }
      if (!"Bone" %in% game$player$items) return(invisible(NULL))

      game$player$remove_item("Bone")
      self$bone_left <- TRUE
      ui_story(HOUND_TEXT$grave)
      ui_say("\nReturn to the Caernarfon tafern to tell the gentleman.")
    },

    reward = function(game) {
      player <- game$player
      ui_story(HOUND_TEXT$reward)

      player$add_gold(HOUND_REWARD_GOLD)
      for (i in seq_len(HOUND_REWARD_CAWLS)) player$add_item("Healing cawl")
      player$add_item("Weldfawr")
      self$status      <- "Complete"
      self$description <- HOUND_DESCRIPTIONS[["Complete"]]

      ui_say(
        "\n", ui_bold("Quest complete"), ". You have gained ", ui_bold(paste(HOUND_REWARD_GOLD, "gold")),
        ", ", ui_bold(paste(HOUND_REWARD_CAWLS, "healing cawls")), ", a potion of ",
        ui_bold("weldfawr"), " and the ", ui_bold(CRACHACH_RING_NAME), ". Use ",
        ui_bold("use_item()"), " to drink the weldfawr."
      )
      receive_ring(player, CRACHACH_RING_NAME)
    }
  )
)
