# Probability that an attack lands, given the attacker's dexterity and the
# defender's agility (both 1-10). A defender's agility can lower the chance
# towards `floor`, and attacker dexterity offsets that reduction.
hit_chance <- function(dexterity, agility, floor) {
  dodge <- (agility / 10) * (1 - (dexterity - 1) / 9)
  max(floor, 1 - dodge)
}

# Probability of escaping a fight; better agility helps, a nimble enemy hurts.
flee_chance <- function(player_agility, enemy_agility) {
  min(max(0.5 + 0.05 * (3 * player_agility - enemy_agility), 0.25), 0.95)
}

# The player's attack roll is strength plus one of these bonuses, with these
# weights, plus the best weapon's bonus.
ATTACK_ROLLS   <- 0:5
ATTACK_WEIGHTS <- c(0.29, 0.24, 0.19, 0.14, 0.09, 0.05)

# Probability of landing a hit, and the damage dealt by a hit: a data frame of
# each possible damage value (after the enemy's armour) and its probability.
attack_odds <- function(player, enemy) {
  power  <- player$strength + ATTACK_ROLLS + player$weapon_bonus()
  damage <- pmax(0, power - enemy$armour)
  dist   <- tapply(ATTACK_WEIGHTS, damage, sum)
  list(
    hit    = hit_chance(player$dexterity, enemy$agility, floor = 0.6),
    damage = data.frame(
      damage = as.integer(names(dist)),
      prob   = as.numeric(dist)
    )
  )
}

# A tiny bar chart, like skimr's inline histograms: one block per damage value,
# tallest where the damage is most likely.
mini_histogram <- function(prob) {
  blocks <- c("\u2581", "\u2582", "\u2583", "\u2584", "\u2585", "\u2586", "\u2587", "\u2588")
  paste(blocks[pmax(1L, round(prob / max(prob) * length(blocks)))], collapse = "")
}

attack_label <- function(player, enemy) {
  odds   <- attack_odds(player, enemy)
  hit    <- sprintf("%d%% to hit", round(100 * odds$hit))
  damage <- odds$damage
  if (max(damage$damage) == 0) {
    return(paste0("Attack (", hit, ", but their armour blocks all damage)"))
  }
  paste0(
    "Attack (", hit, ", damage ", min(damage$damage), "-", max(damage$damage), " ",
    mini_histogram(damage$prob), ")"
  )
}

flee_label <- function(player, enemy, certain = FALSE) {
  if (certain) return("Flee (certain: they won't catch you twice)")
  paste0("Flee (", round(100 * flee_chance(player$agility, enemy$agility)), "% to escape)")
}

# Runs a single fight between the player and one enemy. `on_update` is called
# after each round so the host can redraw the map with fresh stats. If an
# attempt to flee fails, the next one in the same fight always succeeds.
Combat <- R6Class(
  "Combat",
  public = list(
    player  = NULL,
    enemy   = NULL,
    # NULL while fighting, then one of "victory", "fled" or "died"
    outcome = NULL,

    # `game` lets items such as the weldfawr act on the world during a fight.
    initialize = function(player, enemy, on_update = function() NULL, game = NULL) {
      self$player <- player
      self$enemy  <- enemy
      private$game <- game
      private$on_update <- on_update
    },

    run = function() {
      enemy <- self$enemy
      ui_say(
        ui_rule(), "\nA level ", enemy$level, " ", enemy$name, " attacks! ", enemy$description,
        "\nIt has ", enemy$health, " health and ", enemy$armour, " armour."
      )

      while (is.null(self$outcome)) {
        action <- ui_menu(
          c(
            attack_label(self$player, enemy),
            "Use item",
            flee_label(self$player, enemy, certain = private$flee_failed)
          ),
          title = "What action will you take?"
        )

        # Each action returns TRUE if the enemy gets to respond.
        enemy_responds <- switch(
          as.character(action),
          "1" = private$player_attacks(),
          "2" = private$player_uses_item(),
          "3" = private$player_flees(),
          FALSE
        )

        if (is.null(self$outcome) && enemy_responds) {
          private$enemy_attacks()
        }
        if (is.null(self$outcome) && action != 0L) {
          private$on_update()
          private$announce_status()
        }
      }
      invisible(self$outcome)
    }
  ),

  private = list(
    on_update   = NULL,
    game        = NULL,
    flee_failed = FALSE, # a failed escape means the next one always works

    # Returns TRUE if the enemy gets to respond. An item (a Hiraeth bomb) can
    # finish the enemy off, in which case it does not.
    player_uses_item = function() {
      used <- use_item_menu(self$player, private$game, self$enemy)
      if (used && self$enemy$is_dead()) {
        private$win()
        return(FALSE)
      }
      used
    },

    player_attacks = function() {
      enemy <- self$enemy

      landed <- chance(hit_chance(self$player$dexterity, enemy$agility, floor = 0.6))
      if (landed) {
        power <- pick(self$player$strength + ATTACK_ROLLS, ATTACK_WEIGHTS) +
          self$player$weapon_bonus()
        damage <- max(0, power - enemy$armour)
        enemy$take_damage(damage)
        ui_say("You hit for ", damage, " (power ", power, " - ", enemy$armour, " armour).")
      } else {
        ui_say("You miss.")
      }

      if (enemy$is_dead()) {
        private$win()
        return(FALSE)
      }
      TRUE
    },

    enemy_attacks = function() {
      enemy  <- self$enemy
      player <- self$player

      landed <- chance(hit_chance(enemy$dexterity, player$agility, floor = 0.5))
      damage <- if (landed) max(0, enemy$strength - player$total_armour()) else 0
      player$take_damage(damage)

      if (landed) {
        ui_say(enemy$name, " hits you for ", damage, ".")
      } else {
        ui_say(enemy$name, " misses.")
      }

      if (!player$is_alive()) private$lose()
    },

    player_flees = function() {
      enemy  <- self$enemy
      player <- self$player

      escapes <- private$flee_failed || chance(flee_chance(player$agility, enemy$agility))
      if (!escapes) {
        private$flee_failed <- TRUE
        ui_say(enemy$name, " cuts off your escape!")
        return(TRUE)
      }

      # Escaping never costs health, only gold, if there is any to drop.
      if (player$gold > 0) {
        lost <- player$lose_gold(max(ceiling(0.1 * player$gold), 5))
        ui_say("You escape, dropping ", lost, " gold.")
      } else {
        ui_say("You escape.")
      }
      player$escapes <- player$escapes + 1L
      self$outcome <- "fled"
      FALSE
    },

    win = function() {
      enemy  <- self$enemy
      player <- self$player

      player$kills <- player$kills + 1L
      gold <- stats::rpois(1L, player$luck + enemy$level)
      player$add_gold(gold)
      xp <- (enemy$level + pick(0:5)) * 5
      levels_gained <- player$gain_xp(xp)

      ui_say(
        enemy$name, " dies. +", xp, " XP", if (gold > 0) paste0(", +", gold, " gold"), "."
      )
      if (levels_gained > 0L) {
        ui_say(
          "\n", ui_bold(paste0("*** LEVEL UP! You are now level ", player$level, ". ***")),
          "\nYou have ", player$level_ups, " trait point", if (player$level_ups > 1L) "s", " to spend. Use ",
          ui_bold("level_up()"), " to improve your traits.\n"
        )
      }
      self$outcome <- "victory"
    },

    lose = function() {
      ui_say(
        "You were killed by ", self$enemy$name, ". Your part in this story is over.\n",
        "GAME OVER"
      )
      self$outcome <- "died"
    },

    announce_status = function() {
      ui_say(
        "You ", self$player$health, "/", self$player$max_health, " HP  |  ",
        self$enemy$name, " ", self$enemy$health, " HP"
      )
    }
  )
)
