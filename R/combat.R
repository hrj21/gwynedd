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

# Runs a single fight between the player and one enemy. `on_update` is called
# after each round so the host can redraw the map with fresh stats.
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
      ui_say(
        ui_rule(), "\n\n You are being attacked by a level ", self$enemy$level, " ",
        self$enemy$name, "! \n \n", self$enemy$description, "\nThe ", self$enemy$name,
        " has ", self$enemy$health, " health and ", self$enemy$armour, " armour. \n"
      )

      while (is.null(self$outcome)) {
        action <- ui_menu(c("Attack", "Use item", "Flee"), title = "What action will you take?")

        # Each action returns TRUE if the enemy gets to respond.
        enemy_responds <- switch(
          as.character(action),
          "1" = private$player_attacks(),
          "2" = use_item_menu(self$player, private$game),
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
    on_update = NULL,
    game = NULL,

    player_attacks = function() {
      enemy <- self$enemy
      ui_say("You attack. ")

      landed <- chance(hit_chance(self$player$dexterity, enemy$agility, floor = 0.6))
      power <- if (landed) {
        pick(self$player$strength + 0:5, c(0.29, 0.24, 0.19, 0.14, 0.09, 0.05)) +
          self$player$weapon_bonus()
      } else {
        0
      }
      damage <- max(0, power - enemy$armour)
      enemy$take_damage(damage)

      if (landed) {
        ui_say(
          "Your attack landed!\nYour attack strength was ", power, ". The ", enemy$name,
          " has ", enemy$armour, " armour, so your attack did ", damage, " damage."
        )
      } else {
        ui_say("Your attack missed!")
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
      ui_say("\nThe ", enemy$name, " attacks you.")

      landed <- chance(hit_chance(enemy$dexterity, player$agility, floor = 0.5))
      damage <- if (landed) max(0, enemy$strength - player$total_armour()) else 0
      player$take_damage(damage)

      ui_say(
        "The ", enemy$name, "'s attack ", if (landed) "landed" else "missed", "!\n",
        "The ", enemy$name, " did ", damage, " damage.\nYou have ", player$health,
        " health and ", player$total_armour(), " armour."
      )

      if (!player$is_alive()) private$lose()
    },

    player_flees = function() {
      enemy  <- self$enemy
      player <- self$player

      if (!chance(flee_chance(player$agility, enemy$agility))) {
        ui_say("You try to run, but the ", enemy$name, " cuts off your escape!")
        return(TRUE)
      }

      if (player$gold > 0) {
        lost <- player$lose_gold(max(ceiling(0.1 * player$gold), 5))
        ui_say("You ran away but lost ", lost, " gold while fleeing.")
      } else {
        player$take_damage(enemy$strength)
        ui_say("You ran away but took ", enemy$strength, " damage while fleeing.")
        if (!player$is_alive()) {
          private$lose()
          return(FALSE)
        }
      }
      self$outcome <- "fled"
      FALSE
    },

    win = function() {
      enemy  <- self$enemy
      player <- self$player
      ui_say("\nThe ", enemy$name, " is dead!")

      gold <- stats::rpois(1L, player$luck * enemy$level)
      if (gold > 0) {
        player$add_gold(gold)
        ui_say("\nThe ", enemy$name, " dropped ", gold, " gold.")
      }

      xp <- (enemy$level + pick(0:5)) * 10
      ui_say("You gained ", xp, " experience.")
      levels_gained <- player$gain_xp(xp)
      if (levels_gained > 0L) {
        ui_say(
          "\nYou have leveled up! You gained ", levels_gained, " level",
          if (levels_gained > 1L) "s", " and are now level ", player$level,
          ". Use ", ui_bold("level_up()"), " to improve your character traits."
        )
      }
      self$outcome <- "victory"
    },

    lose = function() {
      ui_say(
        "You were killed by the ", self$enemy$name, "!\n",
        "Your part in this story is over.\n",
        "GAME OVER"
      )
      self$outcome <- "died"
    },

    announce_status = function() {
      enemy <- self$enemy
      ui_say(
        "\n", ui_rule(), "\nYou are being attacked by a level ", enemy$level, " ", enemy$name,
        "! \nThe ", enemy$name, " has ", enemy$health, " health and ", enemy$armour,
        " armour. \n"
      )
    }
  )
)
