# A data-driven quest made of ordered steps. The quest starts the first time the
# player visits its `giver` point of interest; after that, each step is
# completed in turn. See quest-errand-specs.R for the quests themselves.
#
# A spec is a list with:
#   name, giver (a POI name), intro (story shown on starting), gives (items
#   handed over on starting), reminder and finished (shown at the giver), done
#   (the log entry once complete), reward (gold paid on completion), and steps.
#
# Each step has a `kind` and a `journal` entry (what the quest log says while
# it is the current step), plus:
#   "collect"  poi, gives     take items from a place
#   "deliver"  poi, needs, gives, missing
#                             hand over items (and optionally receive some)
#   "visit"    poi            just go there
#   "defeat"   enemy, count, gives
#                             win fights against enemies whose name matches the
#                             regular expression `enemy`
# and `text`, the story shown when the step is completed.
ErrandQuest <- R6Class(
  "ErrandQuest",
  inherit = Quest,
  public = list(
    spec     = NULL,
    step     = 0L,
    progress = 0L,

    initialize = function(spec) {
      self$spec <- spec
      super$initialize(spec$name, spec$steps[[1L]]$journal, status = "Hidden")
    },

    on_enter = function(game, poi) {
      spec <- self$spec

      if (self$status == "Complete") {
        if (poi == spec$giver) ui_story(spec$finished)
        return(invisible(NULL))
      }

      acted <- FALSE
      if (self$status == "Hidden") {
        if (poi != spec$giver) return(invisible(NULL))
        private$start(game)
        acted <- TRUE
      }

      # Complete as many steps as this place allows (steps can share a place).
      while (self$status == "Active") {
        outcome <- private$try_step(game, spec$steps[[self$step]], poi)
        if (outcome == "none") break
        acted <- TRUE
        if (outcome == "spoke") break
      }

      if (!acted && poi == spec$giver && self$status == "Active") {
        ui_story(spec$reminder)
      }
      invisible(NULL)
    },

    on_victory = function(game, enemy) {
      if (self$status != "Active") return(invisible(NULL))
      step <- self$spec$steps[[self$step]]
      if (!identical(step$kind, "defeat") || !grepl(step$enemy, enemy$name)) {
        return(invisible(NULL))
      }

      self$progress <- self$progress + 1L
      if (self$progress < step$count) {
        self$describe()
        ui_say("\n", self$name, ": ", self$progress, " of ", step$count, " defeated.")
        return(invisible(NULL))
      }

      ui_story(step$text)
      private$give(step$gives, game)
      private$advance(game)
      invisible(NULL)
    },

    # Keep the quest-log text in step with progress.
    describe = function() {
      step <- if (self$status == "Active") self$spec$steps[[self$step]] else NULL
      self$description <- switch(
        self$status,
        Complete = self$spec$done,
        Active   = {
          text <- step$journal
          if (identical(step$kind, "defeat")) {
            text <- paste0(text, " (", self$progress, " of ", step$count, " so far.)")
          }
          text
        },
        self$spec$steps[[1L]]$journal
      )
      invisible(self)
    },

    to_list = function() {
      list(status = self$status, step = self$step, progress = self$progress)
    },

    restore = function(x) {
      super$restore(x)
      self$step     <- if (is.null(x$step)) 0L else as.integer(x$step)
      self$progress <- if (is.null(x$progress)) 0L else as.integer(x$progress)
      self$describe()
      invisible(self)
    }
  ),

  private = list(
    start = function(game) {
      ui_story(self$spec$intro)
      private$give(self$spec$gives, game)
      self$status <- "Active"
      self$step   <- 1L
      self$describe()
      ui_say("\n", quest_added_notice())
    },

    # "done" if the step was completed here, "spoke" if the quest had
    # something to say but nothing progressed, "none" if it has no business here.
    try_step = function(game, step, poi) {
      if (identical(step$kind, "defeat") || !identical(step$poi, poi)) return("none")

      player <- game$player
      if (identical(step$kind, "deliver") && !all(step$needs %in% player$items)) {
        if (is.null(step$missing)) return("none")
        ui_story(step$missing)
        return("spoke")
      }

      ui_story(step$text)
      if (identical(step$kind, "deliver")) {
        for (item in step$needs) player$remove_item(item)
      }
      private$give(step$gives, game)
      private$advance(game)
      "done"
    },

    give = function(items, game) {
      for (item in unique(items)) {
        n <- sum(items == item)
        if (!is.null(get_item(item)$slot)) {
          receive_ring(game$player, item) # rings come with the one-at-a-time notice
        } else {
          for (i in seq_len(n)) game$player$add_item(item)
          ui_say("\n", ui_bold(paste(count_labels(rep(item, n)), "added to your pack")), ".")
        }
      }
    },

    advance = function(game) {
      self$step     <- self$step + 1L
      self$progress <- 0L
      if (self$step > length(self$spec$steps)) {
        self$status <- "Complete"
        self$describe()
        game$player$add_gold(self$spec$reward)
        ui_say("\n", quest_complete_notice(self$spec$reward))
      } else {
        self$describe()
      }
    }
  )
)

# One ErrandQuest per spec in ERRAND_SPECS.
errand_quests <- function() {
  lapply(ERRAND_SPECS, ErrandQuest$new)
}
