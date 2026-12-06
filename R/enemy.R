ENEMY_STAT_MAX <- 10L

# Scale a base stat by enemy level: +1 per two levels above 1, within bounds.
scale_stat <- function(base, level, lower = 1L) {
  min(max(floor(base + (level - 1) / 2), lower), ENEMY_STAT_MAX)
}

Enemy <- R6Class(
  "Enemy",
  public = list(
    name        = NULL,
    level       = NULL,
    health      = NULL,
    armour      = NULL,
    dexterity   = NULL,
    strength    = NULL,
    agility     = NULL,
    description = NULL,

    # `template` is one row of enemies.csv (as a list or one-row data frame).
    initialize = function(template, level) {
      self$name        <- template$name
      self$level       <- level
      self$health      <- scale_stat(template$health, level)
      self$armour      <- scale_stat(template$armour, level, lower = 0L)
      self$dexterity   <- scale_stat(template$dexterity, level)
      self$strength    <- scale_stat(template$strength, level)
      self$agility     <- scale_stat(template$agility, level)
      self$description <- template$description
    },

    take_damage = function(amount) {
      self$health <- max(self$health - amount, 0)
      invisible(self$health)
    },

    is_dead = function() {
      self$health < 1
    }
  )
)

# Choose an enemy suited to `group` (a terrain group such as "Plain") at a
# level near the player's.
spawn_enemy <- function(group, player_level) {
  encounters <- read_table("encounters.csv")
  encounters <- encounters[encounters$group == group, ]
  if (nrow(encounters) == 0L) {
    stop("No enemies are defined for terrain group '", group, "'.", call. = FALSE)
  }

  name <- pick(encounters$enemy, encounters$weight)
  enemies <- read_table("enemies.csv")
  template <- as.list(enemies[enemies$name == name, ])

  offset <- pick(-2:2, c(0.1, 0.2, 0.4, 0.2, 0.1))
  Enemy$new(template, level = max(offset + player_level, 1L))
}

# A line of atmosphere for `group`, or NULL if the moment is quiet.
ambient_message <- function(group) {
  ambient <- read_table("ambient.csv")
  texts <- c("", ambient$text[ambient$group == group])
  text <- pick(texts)
  if (nzchar(text)) text else NULL
}
