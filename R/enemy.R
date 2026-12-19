ENEMY_STAT_MAX <- 10L
ENEMY_GROWTH_LIMITER <- 4

# Scale a base stat by enemy level: +1 per two levels above 1, within bounds.
scale_stat <- function(base, level, lower = 1L) {
  min(max(floor(base + (level - 1) / ENEMY_GROWTH_LIMITER), lower), ENEMY_STAT_MAX)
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

    # Strip up to `amount` armour (never below 0); returns how much was removed.
    lose_armour = function(amount) {
      removed <- min(amount, self$armour)
      self$armour <- self$armour - removed
      removed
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

# ---- special enemies --------------------------------------------------------

CHAMPION_STAT_CAP <- 8
COMMANDER_STAT    <- 10
COMMANDER_LEVEL   <- 10L
# Her health is this many times what a character of her stats would have.
COMMANDER_HEALTH_MULTIPLIER <- 2

# A champion is an ordinary enemy of the player's level with its attributes
# doubled, up to CHAMPION_STAT_CAP. It is never weaker than an ordinary enemy of
# that level, which can happen at high levels if the cap is applied naively.
champion_enemy <- function(name, level, description = NULL) {
  enemies  <- read_table("enemies.csv")
  template <- as.list(enemies[enemies$name == name, ])
  enemy <- Enemy$new(template, level = level)

  for (stat in c("health", "armour", "dexterity", "strength", "agility")) {
    expected <- enemy[[stat]]
    enemy[[stat]] <- max(expected, min(CHAMPION_STAT_CAP, 2 * expected))
  }
  if (!is.null(description)) enemy$description <- description
  enemy
}

# The Imperial commander: every stat is 10. A new object is made for every
# fight, so after fleeing she is always back at full strength.
commander_enemy <- function() {
  commander <- Enemy$new(
    list(
      name        = "Imperial commander",
      health      = COMMANDER_STAT,
      armour      = COMMANDER_STAT,
      dexterity   = COMMANDER_STAT,
      strength    = COMMANDER_STAT,
      agility     = COMMANDER_STAT,
      description = paste(
        "Tall and scarred, in black plate, the commander of the Imperial army carries a",
        "great war hammer, the same hammer that felled you in the battle."
      )
    ),
    level = COMMANDER_LEVEL
  )
  # Enemy stats are capped at ENEMY_STAT_MAX, so her extra health is set here.
  commander$health <- COMMANDER_HEALTH_MULTIPLIER * COMMANDER_STAT
  commander
}
