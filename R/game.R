SAVE_VERSION <- 2L

# Owns all of the state for one playthrough and the rules that connect the
# pieces: moving, encounters, and quests.
Game <- R6Class(
  "Game",
  public = list(
    player = NULL,
    world  = NULL,
    quests = NULL,
    over   = FALSE,
    # ids of the achievements unlocked so far
    unlocked = character(),

    initialize = function(player = Player$new(),
                          world = World$new(),
                          quests = default_quests()) {
      self$player <- player
      self$world  <- world
      self$quests <- quests
    },

    # Take one step. Returns TRUE if the player moved.
    move = function(direction) {
      delta <- DIRECTIONS[[direction]]
      world <- self$world

      hits <- world$border_hits(delta[[1L]], delta[[2L]])
      if (length(hits) > 0L) {
        for (hit in hits) ui_say(BORDER_MESSAGES[[hit]])
        return(invisible(FALSE))
      }

      target <- world$pos + delta
      if (!world$is_passable(target[[1L]], target[[2L]])) {
        ui_say(WATER_MESSAGE)
        return(invisible(FALSE))
      }

      if (!self$may_enter(world$pos, target)) {
        return(invisible(FALSE))
      }

      world$move_to(target[[1L]], target[[2L]])
      self$player$on_step()
      self$encounter()
      self$update_achievements()

      if (!self$player$is_alive()) {
        self$over <- TRUE
        return(invisible(TRUE))
      }
      ui_redraw_map(self)
      invisible(TRUE)
    },

    # Unlock any achievements the player has now earned, announcing each one.
    # A check that cannot be evaluated (for example a quest that is not part of
    # this game) simply counts as not earned.
    update_achievements = function(announce = TRUE) {
      for (a in ACHIEVEMENTS) {
        if (a$id %in% self$unlocked) next
        earned <- isTRUE(tryCatch(a$check(self), error = function(e) FALSE))
        if (!earned) next
        self$unlocked <- c(self$unlocked, a$id)
        if (announce) ui_achievement(a)
      }
      invisible(self$unlocked)
    },

    # Do any quests (such as locked gates) forbid this step?
    may_enter = function(from, to) {
      for (quest in self$quests) {
        if (!isTRUE(quest$before_move(self, from, to))) return(FALSE)
      }
      TRUE
    },

    # Resolve whatever happens on the player's current tile: a point of
    # interest, an ambush, or just a bit of atmosphere.
    encounter = function() {
      tile <- self$world$tile()
      if (!is.na(tile$poi)) {
        self$visit_poi(tile$poi)
      } else if (chance(self$player$ambush_probability())) {
        self$fight(spawn_enemy(tile$group, self$player$level))
      } else {
        text <- ambient_message(tile$group)
        if (!is.null(text)) ui_say(text)
      }
      invisible(NULL)
    },

    visit_poi = function(poi) {
      description <- poi_description(poi)
      if (!is.null(description)) ui_story(description)
      for (quest in self$quests) quest$on_enter(self, poi)
      invisible(NULL)
    },

    fight = function(enemy) {
      combat <- Combat$new(
        self$player, enemy,
        on_update = function() ui_redraw_map(self),
        game = self
      )
      outcome <- combat$run()
      if (identical(outcome, "victory")) {
        for (quest in self$quests) quest$on_victory(self, enemy)
      }
      invisible(outcome)
    },

    visible_quests = function() {
      Filter(function(q) q$is_visible(), self$quests)
    },

    # Plain-data snapshot for saving. Saving data rather than the R6 objects
    # keeps saves loadable after the code changes.
    to_list = function() {
      list(
        save_version = SAVE_VERSION,
        player = self$player$to_list(),
        world  = self$world$to_list(),
        quests = lapply(self$quests, function(q) q$to_list()),
        achievements = self$unlocked
      )
    }
  )
)

# The scene-setting text for a point of interest, or NULL if it has none.
poi_description <- function(poi) {
  pois <- read_table("pois.csv")
  text <- pois$description[pois$name == poi]
  if (length(text) == 0L || is.na(text[[1L]]) || !nzchar(text[[1L]])) NULL else text[[1L]]
}

# Rebuild a Game from the output of Game$to_list().
restore_game <- function(x) {
  game <- Game$new()
  game$player$restore(x$player)
  game$world$restore(x$world)
  for (name in intersect(names(x$quests), names(game$quests))) {
    game$quests[[name]]$restore(x$quests[[name]])
  }

  if (is.null(x$achievements)) {
    # An older save: credit what has already been earned, without a fanfare.
    game$update_achievements(announce = FALSE)
  } else {
    game$unlocked <- as.character(x$achievements)
  }
  game
}
