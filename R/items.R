# An item the player can carry. Usable items supply an `effect` function that
# takes the player and the game and returns list(consumed = <lgl>, message = <chr>).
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

BRONZE_SWORD_BONUS <- 2
IRON_ARMOUR_BONUS  <- 2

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
        list(consumed = TRUE, message = paste("You healed", healed, "points."))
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
    choice <- ui_menu(count_labels(usable), title = "Select an item to use (0 to cancel):")
    if (choice == 0L) {
      ui_say("You decided not to use anything.")
      return(FALSE)
    }

    item   <- get_item(choices[[choice]])
    result <- item$use(player, game)
    ui_say(result$message)

    if (result$consumed) {
      player$remove_item(item$name)
      ui_say("You now have ", player$health, " health and ", player$total_armour(), " armour.")
      return(TRUE)
    }
    ui_say("You kept the ", item$name, " for later.")
  }
}
