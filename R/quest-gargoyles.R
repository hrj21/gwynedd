CAWRS_REQUIRED <- 3L

GARGOYLE_TEXT <- list(
  # ---- S Bridge to camp -------------------------------------------------
  south_intro = paste(
    "The bridge ends at a heavy gate of black-oiled oak, set between two stone posts. On",
    "each post crouches a gargoyle: one carved from rough red sandstone, the other from",
    "pale, flaking slate. As you step towards the gate, both heads turn on their necks",
    "with a sound like grinding millstones, and look straight through you."
  ),
  south_first = c(
    paste(
      "'Look at it, Gwyn,' grates the red gargoyle. 'Pushing at our gate. Shoving at it.",
      "Wondering why it won't give.'"
    ),
    paste(
      "'A sad sight, Coch,' rumbles the one of pale slate. 'It doesn't know, does it?",
      "Doesn't know the gate only opens from the other side.'"
    ),
    paste(
      "'From the north. Not a soul has told it.' Coch's stone jaw cracks into a grin.",
      "'It will stand there until the crows nest in its hair.' 'Shall we tell it?' 'Where",
      "would be the fun in that?'"
    )
  ),
  south_repeat = list(
    paste(
      "'Still pushing,' says Coch, to no one in particular. 'Still wrong,' agrees Gwyn.",
      "'It really doesn't know that the gate opens from the other side, does it?'"
    ),
    paste(
      "'Perhaps it thinks the gate is stuck,' says Gwyn. 'Perhaps it thinks the gate is",
      "rude,' says Coch. 'The gate is not rude. The gate is simply on the wrong side of",
      "it.'"
    ),
    paste(
      "'Do you suppose it can read the latch?' muses Coch. 'There is no latch on this",
      "side, you old rock,' says Gwyn. 'That is rather the point. Let it wonder.'"
    )
  ),
  south_open = c(
    paste(
      "As you reach the gate from the bridge, the latch lifts by itself and the heavy oak",
      "swings away from you with a long groan."
    ),
    paste(
      "'Gwyn,' says Coch, in a tone of deep disappointment, 'it came from the north.'",
      "'It came from the north,' agrees Gwyn sourly. 'How inconvenient. Now we can't",
      "laugh at it.'"
    ),
    paste(
      "'Go on, then, whatever you are,' sighs Coch. 'The gate is open to you now, from",
      "either side. Don't expect us to be pleased about it.'"
    )
  ),

  # ---- Bridge to Yr Eryri ------------------------------------------------
  eryri_intro = paste(
    "A moss-grown arch of grey stone closes the end of the bridge, and under it hangs a",
    "rusted iron gate, chained shut. A gargoyle crouches on either side of the arch: one",
    "of red sandstone, one of pale slate. Above the gate, at the top of the arch, there is",
    "a wedge-shaped gap where a stone should be."
  ),
  eryri_meet = c(
    paste(
      "'Another one at the gate,' says the red gargoyle to its neighbour. 'Rattling it.",
      "They always rattle, Gwyn.'"
    ),
    paste(
      "'It may as well rattle the mountain, Coch,' says the one of pale slate. 'No gate",
      "has a heart without its keystone. This one will never open.'"
    ),
    "Both heads swivel. 'Ah. It is looking at us.' 'Then it has ears, and eyes. Remarkable.'",
    paste(
      "'Listen, creature,' says Coch. 'The Empire's sappers tore our keystone from the",
      "arch and dragged it into the Ogofau caves, far to the south-west. We cannot fetch",
      "it. We are stone.'"
    ),
    paste(
      "'You, on the other hand, are merely dull,' adds Gwyn. 'Bring it back and set it",
      "beneath us, and the gate will open for you. For good.'"
    )
  ),
  eryri_reminder = list(
    paste(
      "'No keystone,' says Coch, with great satisfaction. 'The Ogofau caves,' says Gwyn,",
      "slowly, as though to a child. 'South-west. Down in the dark.'"
    ),
    paste(
      "'Still rattling the gate,' says Gwyn. 'It does not remember what we told it,' says",
      "Coch. 'The keystone, creature. The Ogofau caves. Fetch it.'"
    )
  ),
  eryri_open = c(
    paste(
      "You heave the keystone up into the gap in the arch, and it settles into place with a",
      "deep, satisfying thud. Dust sifts down. With a shriek of rust, the chains fall away",
      "and the iron gate swings open."
    ),
    paste(
      "'It has done it, Gwyn,' says Coch. 'It is not quite as dull as it looks,' admits",
      "Gwyn. 'Go on, creature. Cross. We shall find something else to mock.'"
    )
  ),

  # ---- N Bridge to camp --------------------------------------------------
  north_intro = paste(
    "At the western end of the bridge, a portcullis of black iron blocks the way, its spikes",
    "rusted the colour of old blood. Beyond it, across the dark water, rises the smoke of the",
    "Imperial camp, and the glint of banners. A gargoyle crouches on either side of the",
    "portcullis: one of red sandstone, one of pale slate."
  ),
  north_meet = c(
    paste(
      "'Another one who thinks it can march into the Imperial camp,' says the red gargoyle,",
      "Coch, to his neighbour. 'Look at it, Gwyn. All elbows and good intentions.'"
    ),
    paste(
      "'It wouldn't last a minute, Coch,' says the one of pale slate. 'The commander eats",
      "creatures like that for breakfast. Better the portcullis stays shut.'"
    ),
    "Both heads swivel. 'It is looking at us.' 'It has understood a word, then. Quick.'",
    paste(
      "'Listen, creature,' says Coch. 'We guard the way to the camp, and we let no one",
      "through who is not ready. Prove it. Defeat three Cawrs, giants of flesh and wood",
      "that terrorise the mountain of Yr Eryri, in the snows of the north-west.'"
    ),
    paste(
      "'Three,' says Gwyn. 'One could be luck. Two could be a mistake. Three is a habit.",
      "We shall know, creature. Stone hears everything. Bring down three, and the",
      "portcullis will rise for you. Not before.'"
    )
  ),
  north_reminder = list(
    paste(
      "'Not enough Cawrs, no camp,' says Coch. 'The giants of Yr Eryri,' says Gwyn, slowly.",
      "'In the snows. Large. Hard to miss. Go and be flattened by a few more.'"
    ),
    paste(
      "'It is back,' says Gwyn. 'Still alive, and still short of giants,' says Coch. 'Perhaps",
      "it is waiting for them to come to it.'"
    )
  ),
  north_victory = paste(
    "The third giant crashes down and lies still. Somewhere far away, you could swear you hear",
    "stone laughing. You have proved yourself against the Cawrs. Return to Coch and Gwyn at the",
    "bridge to the camp."
  ),
  north_open = c(
    paste(
      "As you step towards the portcullis, Coch's head turns slowly. 'It smells of giant,",
      "Gwyn,' he says. 'Three giants,' says Gwyn, with an air of disappointment. 'It has",
      "done it.'"
    ),
    paste(
      "The portcullis shrieks upwards into the stonework. 'Go on, then,' says Coch. 'Go and",
      "meet your commander. Try not to die on the bridge. We should miss the mockery.'"
    )
  ),

  # ---- Ogofau caves ----------------------------------------------------
  caves_first = c(
    paste(
      "The mouth of the Ogofau caves is ringed with scorched earth and the broken spears",
      "of the miners who tried to hold it. Inside, a few torches still sputter on the walls.",
      "Looters have been here; ore sacks lie slashed and spilled across the floor."
    ),
    paste(
      "In a side chamber, discarded among the wreckage, you find a wedge-shaped block of",
      "grey stone, as heavy as a child, still scarred by the chisels that tore it from",
      "some arch. A crude face is carved into it. You heave it onto your back."
    )
  ),
  caves_again = paste(
    "You return to the ruined caves. The torches have burned out, and there is nothing",
    "more here worth taking."
  )
)

# A gate with two gargoyles, Coch and Gwyn, which blocks a bridge until it has
# been opened. Subclasses decide how the gate opens (`try_open()`) and what the
# gargoyles say when the player tries to bypass it (`refuse()`).
#
# The gate sits on the end of a bridge, on a point of interest. While it is
# closed it also stops steps that would slip past it between the bank beside the
# gate and the bridge tiles beyond it, in either direction.
GargoyleGate <- R6Class(
  "GargoyleGate",
  inherit = Quest,
  public = list(
    poi  = NULL,
    open = FALSE,
    met  = FALSE,

    initialize = function(name, description, poi) {
      super$initialize(name, description, status = "Hidden")
      self$poi <- poi
    },

    before_move = function(game, from, to) {
      if (self$open) return(TRUE)
      kind <- private$crossing(game$world, from, to)
      if (kind == "none") return(TRUE)
      if (kind == "bypass") {
        private$refuse(game)
        return(FALSE)
      }
      private$try_open(game, from)
    },

    to_list = function() {
      list(status = self$status, open = self$open, met = self$met)
    },

    restore = function(x) {
      super$restore(x)
      self$open <- isTRUE(x$open)
      self$met  <- isTRUE(x$met)
      invisible(self)
    }
  ),

  private = list(
    bridge = NULL, # cached indices of the bridge tiles the gate sits on

    # "gate" if `to` is the gate tile, "bypass" if the step cuts past it
    # between the bank beside the gate and the bridge beyond, else "none".
    crossing = function(world, from, to) {
      i <- which(world$tiles$poi == self$poi)
      if (length(i) == 0L) return("none") # this gate isn't on the map
      gate <- c(world$tiles$row[[i]], world$tiles$col[[i]])
      from <- as.integer(from)
      to   <- as.integer(to)

      if (identical(to, as.integer(gate))) return("gate")
      if (identical(from, as.integer(gate))) return("none")

      bridge <- private$bridge_cells(world, gate)
      on_bridge <- function(p) world$index(p[[1L]], p[[2L]]) %in% bridge
      near_gate <- function(p) all(abs(p - gate) <= 1L)

      entering <- !on_bridge(from) && near_gate(from) && on_bridge(to)
      leaving  <- on_bridge(from) && !on_bridge(to) && near_gate(to)
      if (entering || leaving) "bypass" else "none"
    },

    # Indices of every bridge tile joined to the gate tile.
    bridge_cells = function(world, gate) {
      if (!is.null(private$bridge)) return(private$bridge)

      is_bridge <- world$tiles$type == "Bridge"
      found    <- world$index(gate[[1L]], gate[[2L]])
      frontier <- found
      while (length(frontier) > 0L) {
        cell <- frontier[[1L]]
        frontier <- frontier[-1L]
        around <- expand.grid(
          row = world$tiles$row[[cell]] + -1:1,
          col = world$tiles$col[[cell]] + -1:1
        )
        around <- around[world$in_bounds_vec(around$row, around$col), ]
        idx <- world$index(around$row, around$col)
        idx <- idx[is_bridge[idx] & !idx %in% found]
        found    <- c(found, idx)
        frontier <- c(frontier, idx)
      }
      private$bridge <- found
      found
    },

    refuse = function(game) stop("not implemented", call. = FALSE),
    try_open = function(game, from) stop("not implemented", call. = FALSE)
  )
)

# The gate at the south end of the bridge to the Imperial camp. It can only be
# opened by walking into it from the north.
SouthGate <- R6Class(
  "SouthGate",
  inherit = GargoyleGate,
  public = list(
    initialize = function() {
      super$initialize(
        "The southern gate",
        "The gate at the south end of the bridge to the camp opens only from the north.",
        poi = "S Bridge to camp"
      )
    },

    # An unremarkable gate, not a quest the player needs to track.
    is_visible = function() FALSE
  ),

  private = list(
    refuse = function(game) {
      text <- GARGOYLE_TEXT
      if (!self$met) {
        self$met <- TRUE
        ui_story(text$south_intro, text$south_first)
      } else {
        ui_story(pick(text$south_repeat))
      }
    },

    try_open = function(game, from) {
      gate_row <- game$world$tiles$row[[which(game$world$tiles$poi == self$poi)]]
      if (from[[1L]] >= gate_row) { # not coming from the north
        private$refuse(game)
        return(FALSE)
      }
      self$open <- TRUE
      self$met  <- TRUE
      ui_story(GARGOYLE_TEXT$south_open)
      TRUE
    }
  )
)

# The gate at the Bridge to Yr Eryri. Coch and Gwyn ask the player to fetch
# their keystone from the Ogofau caves; once it is set in the arch the gate is
# open for good. The keystone can be collected before the quest has begun.
EryriGate <- R6Class(
  "EryriGate",
  inherit = GargoyleGate,
  public = list(
    keystone_found = FALSE,

    initialize = function() {
      super$initialize(
        "The keystone",
        paste(
          "Coch and Gwyn, the gargoyles at the Bridge to Yr Eryri, will open the gate if I",
          "bring back their keystone from the Ogofau caves."
        ),
        poi = "Bridge to Yr Eryri"
      )
    },

    on_enter = function(game, poi) {
      if (poi == "Ogofau caves") private$visit_caves(game)
      invisible(NULL)
    },

    to_list = function() {
      c(super$to_list(), list(keystone_found = self$keystone_found))
    },

    restore = function(x) {
      super$restore(x)
      self$keystone_found <- isTRUE(x$keystone_found)
      if (self$status == "Complete") {
        self$description <- paste(
          "I returned the keystone to Coch and Gwyn, and the gate to Yr Eryri is open."
        )
      }
      invisible(self)
    }
  ),

  private = list(
    visit_caves = function(game) {
      if (self$keystone_found) {
        ui_story(GARGOYLE_TEXT$caves_again)
        return(invisible(NULL))
      }
      self$keystone_found <- TRUE
      game$player$add_item("Keystone")
      ui_story(GARGOYLE_TEXT$caves_first)
      ui_say("\n", ui_bold("Keystone added to your pack"), ".")
    },

    refuse = function(game) {
      text <- GARGOYLE_TEXT
      if (!self$met) {
        self$met <- TRUE
        ui_story(text$eryri_intro, text$eryri_meet)
        if (self$status == "Hidden") {
          self$status <- "Active"
          ui_say("\n", quest_added_notice())
        }
      } else {
        ui_story(pick(text$eryri_reminder))
      }
    },

    try_open = function(game, from) {
      if (!"Keystone" %in% game$player$items) {
        private$refuse(game)
        return(FALSE)
      }

      if (!self$met) ui_story(GARGOYLE_TEXT$eryri_intro)
      game$player$remove_item("Keystone")
      self$open        <- TRUE
      self$met         <- TRUE
      self$status      <- "Complete"
      self$description <- paste(
        "I returned the keystone to Coch and Gwyn, and the gate to Yr Eryri is open."
      )
      ui_story(GARGOYLE_TEXT$eryri_open)
      ui_say("\n", ui_bold("Quest complete"), ". The gate to Yr Eryri is open.")
      TRUE
    }
  )
)

# The gate at the west end of the bridge to the Imperial camp. Coch and Gwyn
# will only raise it for someone who has defeated three Cawrs, giants that
# terrorise the mountain of Yr Eryri. Cawrs beaten before meeting the gargoyles
# still count.
NorthGate <- R6Class(
  "NorthGate",
  inherit = GargoyleGate,
  public = list(
    cawrs_defeated = 0L,

    initialize = function() {
      super$initialize("Prove yourself", "", poi = "N Bridge to camp")
      self$describe()
    },

    # TRUE once enough Cawrs have fallen.
    trial_passed = function() {
      self$cawrs_defeated >= CAWRS_REQUIRED
    },

    on_victory = function(game, enemy) {
      if (enemy$name != "Cawr" || self$trial_passed()) return(invisible(NULL))
      self$cawrs_defeated <- self$cawrs_defeated + 1L
      self$describe()

      if (self$status == "Active") {
        if (self$trial_passed()) {
          ui_say("\n", GARGOYLE_TEXT$north_victory)
        } else {
          ui_say(
            "\nThe giant crashes down. You have defeated ", self$cawrs_defeated, " of ",
            CAWRS_REQUIRED, " Cawrs."
          )
        }
      }
      invisible(NULL)
    },

    # Keep the quest-log text in step with progress.
    describe = function() {
      self$description <- if (self$status == "Complete") {
        NORTH_GATE_DONE
      } else {
        paste0(
          "Coch and Gwyn, the gargoyles at the N Bridge to camp, will only let me into the ",
          "Imperial camp once I have defeated ", CAWRS_REQUIRED, " Cawrs, giants that terrorise ",
          "the mountain of Yr Eryri. Defeated so far: ", self$cawrs_defeated, " of ",
          CAWRS_REQUIRED, "."
        )
      }
      invisible(self)
    },

    to_list = function() {
      c(super$to_list(), list(cawrs_defeated = self$cawrs_defeated))
    },

    restore = function(x) {
      super$restore(x)
      self$cawrs_defeated <- if (!is.null(x$cawrs_defeated)) {
        as.integer(x$cawrs_defeated)
      } else if (isTRUE(x$cawr_defeated)) {
        CAWRS_REQUIRED # saved by the earlier one-Cawr version of the quest
      } else {
        0L
      }
      self$describe()
      invisible(self)
    }
  ),

  private = list(
    refuse = function(game) {
      text <- GARGOYLE_TEXT
      if (!self$met) {
        self$met <- TRUE
        ui_story(text$north_intro, text$north_meet)
        if (self$status == "Hidden") {
          self$status <- "Active"
          ui_say("\n", quest_added_notice())
        }
      } else {
        ui_story(pick(text$north_reminder))
        ui_say(
          "You have defeated ", self$cawrs_defeated, " of ", CAWRS_REQUIRED, " Cawrs."
        )
      }
    },

    try_open = function(game, from) {
      if (!self$trial_passed()) {
        private$refuse(game)
        return(FALSE)
      }

      if (!self$met) ui_story(GARGOYLE_TEXT$north_intro)
      self$open        <- TRUE
      self$met         <- TRUE
      self$status <- "Complete"
      self$describe()
      ui_story(GARGOYLE_TEXT$north_open)
      ui_say("\n", ui_bold("Quest complete"), ". The way to the Imperial camp is open.")
      TRUE
    }
  )
)

NORTH_GATE_DONE <- paste(
  "I defeated three Cawrs, and Coch and Gwyn have opened the gate to the Imperial camp."
)
