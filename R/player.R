TRAITS    <- c("Dexterity", "Strength", "Agility", "Luck")
TRAIT_MAX <- 10L

# Short descriptions shown in the level-up menu.
TRAIT_DESCRIPTIONS <- c(
  Dexterity = "hit more often",
  Strength  = "more damage and max health",
  Agility   = "dodge more often, higher flee chance",
  Luck      = "more gold, fewer ambushes"
)

# Cumulative XP needed for each level.
build_xp_table <- function(levels = 45L, base_xp = 50, growth_rate = 0.08) {
  increments <- round(base_xp * (1 + growth_rate)^(seq_len(levels - 1L) - 1L))
  data.frame(level = seq_len(levels), total_xp = c(0, cumsum(increments)))
}

XP_TABLE <- build_xp_table()

level_for_xp <- function(xp) {
  max(XP_TABLE$level[XP_TABLE$total_xp <= xp])
}

PLAYER_FIELDS <- c(
  "level", "experience", "health", "max_health", "armour", "dexterity",
  "strength", "agility", "luck", "level_ups", "gold", "items",
  "worn", "ring_steps", "kills", "escapes", "steps", "gold_spent"
)

# Fields added after the first release: older saves lack them.
PLAYER_DEFAULTS <- list(
  worn = character(), ring_steps = 0L,
  kills = 0L, escapes = 0L, steps = 0L, gold_spent = 0
)

Player <- R6Class(
  "Player",
  public = list(
    level      = 1L,
    experience = 0,
    health     = 10,
    max_health = 10,
    armour     = 0,
    dexterity  = 1L,
    strength   = 1L,
    agility    = 1L,
    luck       = 1L,
    level_ups  = 0L,
    gold       = 0,
    items      = c("Rusty sword", rep("Healing cawl", 10L), rep("Hiraeth bomb", 2L)),
    worn       = character(),
    ring_steps = 0L,
    # Lifetime counters, used by achievements.
    kills      = 0L,
    escapes    = 0L,
    steps      = 0L,
    gold_spent = 0,

    is_alive = function() {
      self$health >= 1
    },

    take_damage = function(amount) {
      self$health <- max(self$health - amount, 0)
      invisible(self$health)
    },

    # Heal up to max_health; returns how much was actually healed.
    heal = function(amount) {
      healed <- min(amount, self$max_health - self$health)
      self$health <- self$health + healed
      healed
    },

    # Gold spent on purchases and bribes (as opposed to lost while fleeing).
    spend_gold = function(amount) {
      spent <- self$lose_gold(amount)
      self$gold_spent <- self$gold_spent + spent
      invisible(spent)
    },

    add_gold = function(amount) {
      self$gold <- self$gold + amount
      invisible(self$gold)
    },

    # Lose up to `amount` gold; returns how much was actually lost.
    lose_gold = function(amount) {
      lost <- min(amount, self$gold)
      self$gold <- self$gold - lost
      lost
    },

    add_item = function(name) {
      self$items <- c(self$items, name)
      invisible(self)
    },

    # Remove one copy of an item. A worn item that is no longer carried is
    # taken off.
    remove_item = function(name) {
      i <- match(name, self$items)
      if (is.na(i)) stop("No item called '", name, "' in inventory.", call. = FALSE)
      self$items <- self$items[-i]
      if (!name %in% self$items) self$unwear(name)
      invisible(self)
    },

    is_wearing = function(name) {
      name %in% self$worn
    },

    # Worn items in the same slot as `slot` (for example the ring being worn).
    worn_in_slot = function(slot) {
      Filter(function(w) identical(get_item(w)$slot, slot), self$worn)
    },

    # Put on an item that is in the pack. Anything already worn in the same
    # slot is taken off, so only one ring can be worn at once. Returns the
    # names of any items taken off.
    wear = function(name) {
      if (!name %in% self$items) stop("You are not carrying '", name, "'.", call. = FALSE)
      slot <- get_item(name)$slot
      removed <- character()
      if (!is.null(slot)) {
        removed <- setdiff(unlist(self$worn_in_slot(slot)), name)
        self$worn <- setdiff(self$worn, removed)
      }
      self$worn <- union(self$worn, name)
      self$ring_steps <- 0L
      invisible(removed)
    },

    unwear = function(name) {
      self$worn <- setdiff(self$worn, name)
      self$ring_steps <- 0L
      invisible(self)
    },

    # Called after every step the player takes. The Ring of the Crachach pays
    # CRACHACH_GOLD gold a step, and the Ring of Iechyd da heals RING_HEAL
    # health every RING_STEPS steps, while worn. Returns the health restored.
    on_step = function() {
      self$steps <- self$steps + 1L
      if (self$is_wearing(CRACHACH_RING_NAME)) self$add_gold(CRACHACH_GOLD)
      if (!self$is_wearing(RING_NAME)) return(0)
      self$ring_steps <- self$ring_steps + 1L
      if (self$ring_steps %% RING_STEPS == 0L) self$heal(RING_HEAL) else 0
    },

    # Extra attack strength from the best weapon carried.
    weapon_bonus = function() {
      bonuses <- vapply(self$items, function(i) get_item(i)$damage_bonus, numeric(1))
      max(0, bonuses)
    },

    # Armour from the base value plus any armour carried.
    total_armour = function() {
      bonuses <- vapply(self$items, function(i) get_item(i)$armour_bonus, numeric(1))
      self$armour + sum(bonuses)
    },

    # Chance of being ambushed when travelling over open ground.
    ambush_probability = function() {
      0.2 - self$luck / 120
    },

    # Award XP; returns the number of levels gained.
    gain_xp = function(xp) {
      self$experience <- self$experience + xp
      new_level <- level_for_xp(self$experience)
      gained <- max(new_level - self$level, 0L)
      if (gained > 0L) {
        self$level <- new_level
        self$level_ups <- self$level_ups + gained
      }
      gained
    },

    # Spend a level-up on a trait; FALSE if none available or trait is maxed.
    improve = function(trait) {
      trait <- match.arg(trait, TRAITS)
      field <- tolower(trait)
      if (self$level_ups < 1L || self[[field]] >= TRAIT_MAX) {
        return(FALSE)
      }
      self[[field]] <- self[[field]] + 1L
      if (trait == "Strength") {
        self$max_health <- self$max_health + 1
      }
      self$level_ups <- self$level_ups - 1L
      TRUE
    },

    to_list = function() {
      stats::setNames(lapply(PLAYER_FIELDS, function(f) self[[f]]), PLAYER_FIELDS)
    },

    restore = function(x) {
      missing <- setdiff(PLAYER_FIELDS, c(names(x), names(PLAYER_DEFAULTS)))
      if (length(missing) > 0L) {
        stop("Save file is missing player field(s): ", paste(missing, collapse = ", "), call. = FALSE)
      }
      for (f in PLAYER_FIELDS) {
        self[[f]] <- if (f %in% names(x)) x[[f]] else PLAYER_DEFAULTS[[f]]
      }
      invisible(self)
    }
  )
)
