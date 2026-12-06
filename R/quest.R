# Base quest. Subclasses override `on_enter()` to react when the player steps
# onto a point of interest (POI). Status is "Hidden", "Active" or "Complete".
Quest <- R6Class(
  "Quest",
  public = list(
    name        = NULL,
    description = NULL,
    status      = NULL,

    initialize = function(name, description, status = "Active") {
      self$name        <- name
      self$description <- description
      self$status      <- status
    },

    # Called with the game and the name of the POI the player just entered.
    on_enter = function(game, poi) {
      invisible(NULL)
    },

    # Hidden quests are not shown in the quest log.
    is_visible = function() {
      self$status %in% c("Active", "Complete")
    },

    to_list = function() {
      list(status = self$status)
    },

    restore = function(x) {
      self$status <- x$status
      invisible(self)
    }
  )
)

quest_added_notice <- function() {
  paste0(ui_bold("Quest added"), ". Use ", ui_bold("quests()"), " to display active quests.")
}

quest_complete_notice <- function(gold) {
  paste0(
    ui_bold("Quest complete"), ". You have gained ", ui_bold(paste(gold, "gold")),
    ". Use ", ui_bold("quests()"), " to display active quests."
  )
}

# The player's quests, in log order.
default_quests <- function() {
  quests <- list(
    Quest$new(
      "Liberate Gwynedd",
      "The Imperial commander and her army are in the North. I must defeat her and scatter her forces."
    ),
    MissingDaughterQuest$new(),
    BlacksmithQuest$new(),
    HoundGraveQuest$new()
  )
  stats::setNames(quests, vapply(quests, function(q) q$name, character(1)))
}
