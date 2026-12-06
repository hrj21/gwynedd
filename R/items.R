# An item the player can carry. Usable items supply an `effect` function that
# takes the player and returns list(consumed = <lgl>, message = <chr>).
Item <- R6Class(
  "Item",
  public = list(
    name        = NULL,
    description = NULL,
    usable      = FALSE,
    effect      = NULL,

    initialize = function(name, description, usable = FALSE, effect = NULL) {
      self$name        <- name
      self$description <- description
      self$usable      <- usable
      self$effect      <- effect
    },

    use = function(player) {
      if (!self$usable) {
        return(list(consumed = FALSE, message = paste0("The ", self$name, " cannot be used.")))
      }
      self$effect(player)
    }
  )
)

# Every item in the game, keyed by name. Add new items here.
item_catalogue <- function() {
  list(
    "Rusty sword" = Item$new(
      "Rusty sword",
      "An old short sword. It isn't very sharp, but it's yours."
    ),
    "Healing cawl" = Item$new(
      "Healing cawl",
      "A hearty broth that restores 5 health.",
      usable = TRUE,
      effect = function(player) {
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
use_item_menu <- function(player) {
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
    result <- item$use(player)
    ui_say(result$message)

    if (result$consumed) {
      player$remove_item(item$name)
      ui_say("You now have ", player$health, " health and ", player$armour, " armour.")
      return(TRUE)
    }
    ui_say("You kept the ", item$name, " for later.")
  }
}
