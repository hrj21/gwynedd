# An item the player can carry. Usable items supply an `effect` function that
# takes the player and the game and returns list(consumed = <lgl>, message = <chr>),
# plus show_status = TRUE if health and armour should be reported afterwards.
# Gear adds `damage_bonus` (best weapon carried) or `armour_bonus` (summed).
Item <- R6Class(
  "Item",
  public = list(
    name        = NULL,
    description = NULL,
    usable      = FALSE,
    effect      = NULL,
    damage_bonus = 0,
    armour_bonus = 0,

    initialize = function(name, description, usable = FALSE, effect = NULL,
                          damage_bonus = 0, armour_bonus = 0) {
      self$name         <- name
      self$description  <- description
      self$usable       <- usable
      self$effect       <- effect
      self$damage_bonus <- damage_bonus
      self$armour_bonus <- armour_bonus
    },

    # `game` is NULL when no game is available (e.g. in unit tests).
    use = function(player, game = NULL) {
      if (!self$usable) {
        return(list(consumed = FALSE, message = paste0("The ", self$name, " cannot be used.")))
      }
      self$effect(player, game)
    }
  )
)

# The Ring of Iechyd da heals RING_HEAL health every RING_STEPS squares travelled.
RING_NAME  <- "Ring of Iechyd da"
RING_HEAL  <- 1
RING_STEPS <- 2L

BRONZE_SWORD_BONUS <- 2
IRON_ARMOUR_BONUS  <- 2
# Steel is one step better than bronze, the same step bronze was over rusty iron.
STEEL_SWORD_BONUS  <- BRONZE_SWORD_BONUS + 2

# Reveals tiles within this distance of the player: a 7 x 7 block without its
# corners, which is as close to a circle as the grid allows.
WELDFAWR_RADIUS <- 3.5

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
      "A straight, supple branch of rowan from Gelert's grave, for a new harp neck."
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
      paste(
        "A plain silver ring engraved with a Welsh toast. While worn, it restores 1 health",
        "for every 2 squares you travel."
      ),
      usable = TRUE,
      effect = function(player, game) {
        if (player$is_wearing(RING_NAME)) {
          player$unwear(RING_NAME)
          list(consumed = FALSE, used = TRUE, message = "You slip the Ring of Iechyd da off your finger.")
        } else {
          player$wear(RING_NAME)
          list(
            consumed = FALSE, used = TRUE,
            message = "You slip on the Ring of Iechyd da. A gentle warmth spreads through your hand."
          )
        }
      }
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
usable_items <- function(player) {
  catalogue <- item_catalogue()
  is_usable <- vapply(player$items, function(i) isTRUE(catalogue[[i]]$usable), logical(1))
  player$items[is_usable]
}

# "Healing cawl" or "Healing cawl (x2)"
count_labels <- function(x) {
  counts <- table(factor(x, levels = unique(x)))
  paste0(names(counts), ifelse(counts > 1L, paste0(" (x", counts, ")"), ""))
}

# Labels for a list of items: grouped counts, plus "(worn)" on anything worn.
item_labels <- function(player, items = player$items) {
  paste0(count_labels(items), ifelse(unique(items) %in% player$worn, " (worn)", ""))
}

# Menu loop for choosing and using an item. Returns TRUE if an item was
# consumed (i.e. a turn was spent), FALSE if the player backed out.
use_item_menu <- function(player, game = NULL) {
  repeat {
    usable <- usable_items(player)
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
    result <- item$use(player, game)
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
