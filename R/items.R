# An item the player can carry. Usable items supply an `effect` function that
# takes the player and the game and returns list(consumed = <lgl>, message = <chr>),
# plus show_status = TRUE if health and armour should be reported afterwards.
# Gear adds `damage_bonus` (best weapon carried) or `armour_bonus` (summed).
# A `battle_only` item can only be used in a fight, and its effect then also
# receives the enemy. A `hint` is a short note on what it does, shown in menus.
Item <- R6Class(
  "Item",
  public = list(
    name        = NULL,
    description = NULL,
    usable      = FALSE,
    effect      = NULL,
    damage_bonus = 0,
    armour_bonus = 0,
    # Wearable items share a slot, and only one item per slot can be worn.
    slot         = NULL,
    battle_only  = FALSE,
    hint         = NULL,
    # For wearable items: what they do while worn, as a phrase such as
    # "earns you 5 gold for every square you travel".
    worn_effect  = NULL,

    initialize = function(name, description, usable = FALSE, effect = NULL,
                          damage_bonus = 0, armour_bonus = 0, slot = NULL,
                          battle_only = FALSE, hint = NULL, worn_effect = NULL) {
      self$worn_effect  <- worn_effect
      self$slot         <- slot
      self$battle_only  <- battle_only
      self$hint         <- hint
      self$name         <- name
      self$description  <- description
      self$usable       <- usable
      self$effect       <- effect
      self$damage_bonus <- damage_bonus
      self$armour_bonus <- armour_bonus
    },

    # `game` is NULL when no game is available (e.g. in unit tests), and
    # `enemy` is NULL outside a fight.
    use = function(player, game = NULL, enemy = NULL) {
      if (!self$usable) {
        return(list(consumed = FALSE, message = paste0("The ", self$name, " cannot be used.")))
      }
      if (self$battle_only && is.null(enemy)) {
        return(list(consumed = FALSE, message = paste0("The ", self$name, " can only be used in battle.")))
      }
      if ("enemy" %in% names(formals(self$effect))) {
        self$effect(player, game, enemy)
      } else {
        self$effect(player, game)
      }
    }
  )
)

# The Ring of Iechyd da heals RING_HEAL health every RING_STEPS squares travelled.
RING_NAME  <- "Ring of Iechyd da"
RING_HEAL  <- 1
RING_STEPS <- 2L

# The Ring of the Crachach earns CRACHACH_GOLD gold for every square travelled.
CRACHACH_RING_NAME <- "Ring of the Crachach"
CRACHACH_GOLD      <- 5

RING_SLOT <- "ring"

# The Hiraeth bomb does a fixed amount of damage to any enemy, whatever its
# armour or level, and whatever the player's own level.
HIRAETH_BOMB_DAMAGE <- 3
# It also strips this much armour from the enemy (never below 0) for the rest
# of the fight.
HIRAETH_BOMB_ARMOUR_LOSS <- 3

# Effect shared by the magic rings: put the ring on (taking off any other ring,
# since only one can be worn at once) or take it off.
ring_effect <- function(name) {
  force(name)
  function(player, game) {
    if (player$is_wearing(name)) {
      player$unwear(name)
      message <- paste0("You slip the ", name, " off your finger.")
    } else {
      removed <- player$wear(name)
      message <- paste0(
        "You slip on the ", name, ".",
        if (length(removed) > 0L) paste0(" (You take off the ", removed[[1L]], " first.)")
      )
    }
    list(consumed = FALSE, used = TRUE, message = message)
  }
}

# Hand the player a magic ring. They put it on if they are not already wearing
# one; either way they are told only one can be worn at once.
receive_ring <- function(player, name) {
  player$add_item(name)
  ui_say("\n", ui_bold(paste(name, "added to your pack")), ".")

  worn_effect <- get_item(name)$worn_effect
  if (!is.null(worn_effect)) ui_say("When worn, it ", worn_effect, ".")

  already <- player$worn_in_slot(RING_SLOT)
  if (length(already) == 0L) {
    player$wear(name)
    ui_say("You put it on.")
  } else {
    ui_say("You are already wearing the ", already[[1L]], ", so it stays in your pack.")
  }
  ui_say(
    "Only one magic ring can be worn at once. Use ", ui_bold("use_item()"),
    " to swap between your rings."
  )
  invisible(NULL)
}

BRONZE_SWORD_BONUS <- 2
IRON_ARMOUR_BONUS  <- 2
# Steel is one step better than bronze, the same step bronze was over rusty iron.
STEEL_SWORD_BONUS  <- BRONZE_SWORD_BONUS + 2

# Reveals tiles within this distance of the player: a 9 x 9 block without its
# corners, which is as close to a circle as the grid allows.
WELDFAWR_RADIUS <- 4.5

# Every item in the game, keyed by name. Add new items here.
item_catalogue <- function() {
  list(
    "Rusty sword" = Item$new(
      "Rusty sword",
      "An old short sword. It isn't very sharp, but it's yours."
    ),
    "Bronze sword" = Item$new(
      "Bronze sword",
      "A well-balanced blade, forged by the blacksmith. Adds 2 to your attack strength.",
      damage_bonus = BRONZE_SWORD_BONUS
    ),
    "Steel sword" = Item$new(
      "Steel sword",
      "A fine steel blade, balanced and keen. Adds 4 to your attack strength.",
      damage_bonus = STEEL_SWORD_BONUS
    ),
    "Iron armour" = Item$new(
      "Iron armour",
      "Heavy plates of iron, forged by the blacksmith. Adds 2 armour.",
      armour_bonus = IRON_ARMOUR_BONUS
    ),
    "Copper ingot" = Item$new(
      "Copper ingot",
      "A bar of copper salvaged from Copperopolis. A blacksmith could use it."
    ),
    "Iron ingot" = Item$new(
      "Iron ingot",
      "A bar of iron salvaged from Talbot Port. A blacksmith could use it."
    ),
    "Sealed letter" = Item$new(
      "Sealed letter",
      "A letter sealed with black wax, addressed to Gruffydd Ddu, a merchant in Caernarfon."
    ),
    "Merchant's reply" = Item$new(
      "Merchant's reply",
      "A few hasty lines scrawled on the back of a letter, for Si\u00f4n the drover."
    ),
    "Harp strings" = Item$new(
      "Harp strings",
      "A coil of fine gut strings, wrapped in cloth, for the bard Branwen's harp."
    ),
    "Rowan wood" = Item$new(
      "Rowan wood",
      "A straight, pale shaft of rowan from an Imperial armoury, for a new harp neck."
    ),
    "Gold torc" = Item$new(
      "Gold torc",
      "A heavy, twisted collar of gold, far too big for a man. It belongs in the giant's barrow."
    ),
    "Shield boss" = Item$new(
      "Shield boss",
      "A dome of engraved bronze from a giant's shield. It belongs in the giant's barrow."
    ),
    "Imperial ledger" = Item$new(
      "Imperial ledger",
      "The Empire's quartermaster's ledger, stolen by a spy. The war council would pay dearly for it."
    ),
    "Cell key" = Item$new(
      "Cell key",
      "A heavy iron key on a leather thong, taken from an Imperial guard. It opens the gaol at Caerhun."
    ),
    "Locket" = Item$new(
      "Locket",
      "A simple locket taken from the body of a young soldier. Her father will want it."
    ),
    "Rygbi ball" = Item$new(
      "Rygbi ball",
      "A mud-caked oval ball, stitched leather scuffed from a hundred matches."
    ),
    "Ring of Iechyd da" = Item$new(
      "Ring of Iechyd da",
      paste0(
        "A plain silver ring engraved with a Welsh toast. While worn, it restores ", RING_HEAL,
        " health for every ", RING_STEPS, " squares you travel."
      ),
      usable      = TRUE,
      slot        = RING_SLOT,
      worn_effect = paste0("restores ", RING_HEAL, " health for every ", RING_STEPS, " squares you travel"),
      effect      = ring_effect(RING_NAME)
    ),
    "Hiraeth bomb" = Item$new(
      "Hiraeth bomb",
      paste(
        "A clay jar sealed with wax, full of longing for a home that is gone. Thrown, it",
        "bursts into a wave of yearning that wounds any foe, whatever its armour, and",
        "strips away some of that armour for the rest of the fight. Only useful in a fight."
      ),
      usable      = TRUE,
      battle_only = TRUE,
      hint        = paste0(HIRAETH_BOMB_DAMAGE, " damage, -", HIRAETH_BOMB_ARMOUR_LOSS, " armour"),
      effect      = function(player, game, enemy) {
        enemy$take_damage(HIRAETH_BOMB_DAMAGE)
        stripped <- if (enemy$is_dead()) 0 else enemy$lose_armour(HIRAETH_BOMB_ARMOUR_LOSS)
        list(
          consumed = TRUE,
          message  = paste0(
            "You hurl a Hiraeth bomb. ", enemy$name, " takes ", HIRAETH_BOMB_DAMAGE, " damage",
            if (stripped > 0) paste0(" and loses ", stripped, " armour"), "."
          )
        )
      }
    ),
    "Ring of the Crachach" = Item$new(
      CRACHACH_RING_NAME,
      paste0(
        "A heavy gold ring set with a fat garnet, the sort the Welsh gentry wear to be ",
        "noticed. While worn, it earns you ", CRACHACH_GOLD, " gold for every square you travel."
      ),
      usable      = TRUE,
      slot        = RING_SLOT,
      worn_effect = paste0("earns you ", CRACHACH_GOLD, " gold for every square you travel"),
      effect      = ring_effect(CRACHACH_RING_NAME)
    ),
    "Keystone" = Item$new(
      "Keystone",
      "A heavy, wedge-shaped block of carved grey stone. It belongs in an arch."
    ),
    "Bone" = Item$new(
      "Bone",
      "A large, well-gnawed bone. It was a hound's favourite."
    ),
    "Weldfawr" = Item$new(
      "Weldfawr",
      "A milky blue potion. Drink it to reveal the land around you.",
      usable = TRUE,
      effect = function(player, game) {
        if (is.null(game)) {
          return(list(consumed = FALSE, message = "You can't use the weldfawr right now."))
        }
        pos <- game$world$pos
        revealed <- game$world$reveal_disc(pos[[1L]], pos[[2L]], WELDFAWR_RADIUS)
        if (revealed == 0L) {
          return(list(
            consumed = FALSE,
            message = "You've already seen everything the weldfawr would show you here."
          ))
        }
        list(
          consumed = TRUE,
          message = paste(
            "You drink the weldfawr. The world sharpens, and the fog lifts from the land",
            "around you."
          )
        )
      }
    ),
    "Healing cawl" = Item$new(
      "Healing cawl",
      "A hearty broth that restores 5 health.",
      usable = TRUE,
      effect = function(player, game) {
        if (player$health >= player$max_health) {
          return(list(consumed = FALSE, message = "You're already at maximum health."))
        }
        healed <- player$heal(5)
        list(
          consumed = TRUE,
          message = paste("You healed", healed, "points."),
          show_status = TRUE
        )
      }
    )
  )
}

get_item <- function(name) {
  item <- item_catalogue()[[name]]
  if (is.null(item)) stop("Unknown item: ", name, call. = FALSE)
  item
}

# Names of the usable items in the player's pack (duplicates included).
# Items the player can use now: battle-only items are offered only in a fight.
usable_items <- function(player, in_battle = FALSE) {
  catalogue <- item_catalogue()
  is_usable <- vapply(
    player$items,
    function(i) {
      item <- catalogue[[i]]
      isTRUE(item$usable) && (in_battle || !item$battle_only)
    },
    logical(1)
  )
  player$items[is_usable]
}

# "Healing cawl" or "Healing cawl (x2)"
count_labels <- function(x) {
  counts <- table(factor(x, levels = unique(x)))
  paste0(names(counts), ifelse(counts > 1L, paste0(" (x", counts, ")"), ""))
}

# Labels for a list of items: grouped counts, plus "(worn)" on anything worn and
# a short note on what an item does where it has one.
item_labels <- function(player, items = player$items) {
  names <- unique(items)
  hints <- vapply(
    names,
    function(i) {
      hint <- get_item(i)$hint
      if (is.null(hint)) "" else paste0(" - ", hint)
    },
    character(1)
  )
  paste0(count_labels(items), ifelse(names %in% player$worn, " (worn)", ""), unname(hints))
}

# Menu loop for choosing and using an item. Returns TRUE if an item was
# consumed (i.e. a turn was spent), FALSE if the player backed out. Pass the
# `enemy` when in a fight to offer battle-only items too.
use_item_menu <- function(player, game = NULL, enemy = NULL) {
  repeat {
    usable <- usable_items(player, in_battle = !is.null(enemy))
    if (length(usable) == 0L) {
      ui_say("You rummage through your pack... but you have no usable items!")
      return(FALSE)
    }

    choices <- unique(usable)
    choice <- ui_menu(item_labels(player, usable), title = "Select an item to use (0 to cancel):")
    if (choice == 0L) {
      ui_say("You decided not to use anything.")
      return(FALSE)
    }

    item   <- get_item(choices[[choice]])
    result <- item$use(player, game, enemy)
    ui_say(result$message)

    if (result$consumed) {
      player$remove_item(item$name)
      if (isTRUE(result$show_status)) {
        ui_say("You now have ", player$health, " health and ", player$total_armour(), " armour.")
      }
      return(TRUE)
    }
    # Gear that is put on or taken off spends the turn without being used up.
    if (isTRUE(result$used)) return(TRUE)
    ui_say("You kept the ", item$name, " for later.")
  }
}
