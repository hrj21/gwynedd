# Achievements, in the style of Steam or Xbox. Each one is checked after every
# step the player takes, and after using an item or levelling up. Once unlocked
# an achievement stays unlocked and is saved with the game.
#
# An achievement is built with achievement() for a yes/no condition, or
# counter() for one with a count to work towards (which also shows progress).

achievement <- function(id, name, description, check, progress = NULL, hidden = FALSE) {
  list(
    id = id, name = name, description = description,
    check = check, progress = progress, hidden = hidden
  )
}

# An achievement earned by reaching `target` on a counter. `current` takes the
# game and returns the number so far. `unit` is shown after both numbers.
counter <- function(id, name, description, current, target, unit = "", hidden = FALSE) {
  achievement(
    id, name, description,
    check    = function(game) current(game) >= target,
    progress = function(game) list(current = min(current(game), target), target = target, unit = unit),
    hidden   = hidden
  )
}

quest_status <- function(game, name) game$quests[[name]]$status

quest_complete <- function(game, name) identical(quest_status(game, name), "Complete")

# Every quest the player can finish, for "Everybody's friend".
side_quest_names <- function() {
  c(
    "Missing daughter", "A bone for Gelert", "A ball for the hamlet",
    "The blacksmith's commission",
    vapply(ERRAND_SPECS, function(s) s$name, character(1))
  )
}

map_revealed_percent <- function(game) {
  round(100 * mean(game$world$tiles$seen))
}

ACHIEVEMENTS <- list(
  # ---- fighting -----------------------------------------------------------
  achievement(
    "first_blood", "First blood", "Defeat your first enemy.",
    check = function(game) game$player$kills >= 1L
  ),
  counter(
    "monster_hunter", "Monster hunter", "Defeat 25 enemies.",
    current = function(game) game$player$kills, target = 25L
  ),
  achievement(
    "live_to_fight", "Live to fight another day", "Escape from a fight.",
    check = function(game) game$player$escapes >= 1L
  ),
  achievement(
    "giant_slayer", "Giant slayer", "Defeat three Cawrs on the mountain of Yr Eryri.",
    check = function(game) game$quests[["Prove yourself"]]$trial_passed()
  ),
  achievement(
    "break_the_seal", "Break the seal", "Defeat the Shield of Chirk and the Pike of Powis.",
    check = function(game) game$quests[["Storm Conwy Castle"]]$champions_defeated()
  ),
  achievement(
    "liberator", "Liberator of Gwynedd", "Defeat the Imperial commander.",
    check  = function(game) quest_complete(game, "Liberate Gwynedd"),
    hidden = TRUE
  ),

  # ---- growing stronger ------------------------------------------------------
  counter(
    "seasoned", "Seasoned", "Reach level 5.",
    current = function(game) game$player$level, target = 5L
  ),
  counter(
    "veteran", "Veteran", "Reach level 10.",
    current = function(game) game$player$level, target = 10L
  ),
  achievement(
    "bronze_age", "Bronze age", "Have the blacksmith forge you a bronze sword.",
    check = function(game) game$quests[["The blacksmith's commission"]]$stage %in% c("iron", "done")
  ),
  achievement(
    "armed_to_the_teeth", "Armed to the teeth", "Own the steel sword and the iron armour.",
    check = function(game) all(c("Steel sword", "Iron armour") %in% game$player$items)
  ),
  achievement(
    "magic_touch", "Magic touch", "Find a magic ring.",
    check = function(game) any(c(RING_NAME, CRACHACH_RING_NAME) %in% game$player$items)
  ),
  achievement(
    "jewellery_box", "Jewellery box", "Own both magic rings, though you can only wear one.",
    check = function(game) all(c(RING_NAME, CRACHACH_RING_NAME) %in% game$player$items)
  ),

  # ---- gold ------------------------------------------------------------------
  counter(
    "big_spender", "Hey big spender", "Spend 300 gold in total.",
    current = function(game) game$player$gold_spent, target = 300
  ),
  counter(
    "moneybags", "Moneybags", "Carry 500 gold at once.",
    current = function(game) game$player$gold, target = 500
  ),

  # ---- exploring ----------------------------------------------------------------
  counter(
    "cartographer", "Cartographer", "Reveal 90% of the map.",
    current = map_revealed_percent, target = 90L, unit = "%"
  ),
  counter(
    "footsore", "Footsore", "Travel 500 squares.",
    current = function(game) game$player$steps, target = 500L
  ),
  achievement(
    "gate_crasher", "Gate crasher", "Open all three gargoyle gates.",
    check = function(game) {
      all(vapply(
        c("The southern gate", "The keystone", "Prove yourself"),
        function(q) isTRUE(game$quests[[q]]$open),
        logical(1)
      ))
    }
  ),

  # ---- quests --------------------------------------------------------------------
  counter(
    "helping_hand", "Helping hand", "Complete three quests.",
    current = function(game) {
      sum(vapply(game$quests, function(q) identical(q$status, "Complete"), logical(1)))
    },
    target = 3L
  ),
  achievement(
    "good_boy", "Who's a good boy?", "Leave a bone on Gelert's grave.",
    check = function(game) quest_complete(game, "A bone for Gelert")
  ),
  achievement(
    "try", "Try!", "Bring the hamlet's rygbi ball home.",
    check = function(game) quest_complete(game, "A ball for the hamlet")
  ),
  achievement(
    "everybodys_friend", "Everybody's friend", "Complete every side quest.",
    check = function(game) all(vapply(side_quest_names(), function(q) quest_complete(game, q), logical(1)))
  )
)

# ---- showing them ----------------------------------------------------------------

achievement_progress <- function(a, game) {
  if (is.null(a$progress)) return("")
  p <- a$progress(game)
  paste0(" (", p$current, p$unit, "/", p$target, p$unit, ")")
}

# The text of the achievements screen, as a character vector of lines.
achievement_lines <- function(game) {
  unlocked <- vapply(ACHIEVEMENTS, function(a) a$id %in% game$unlocked, logical(1))

  line <- function(a, done) {
    if (!done && a$hidden) return("  [ ] ???  (hidden achievement)")
    paste0(
      if (done) "  [x] " else "  [ ] ",
      ui_bold(a$name), " - ", a$description,
      if (!done) achievement_progress(a, game)
    )
  }

  c(
    paste0("Achievements: ", sum(unlocked), " of ", length(ACHIEVEMENTS), " unlocked"),
    "",
    paste0("Unlocked (", sum(unlocked), ")"),
    if (any(unlocked)) {
      vapply(ACHIEVEMENTS[unlocked], line, character(1), done = TRUE)
    } else {
      "  none yet"
    },
    "",
    paste0("Locked (", sum(!unlocked), ")"),
    if (any(!unlocked)) {
      vapply(ACHIEVEMENTS[!unlocked], line, character(1), done = FALSE)
    } else {
      "  none left. You have done everything."
    }
  )
}

#' Show your achievements
#'
#' @description
#' Lists the achievements you have unlocked and those still to earn, with
#' progress towards the ones that need a count. A few are hidden until you
#' earn them.
#'
#' @return Invisibly, `NULL`.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   # Achievements are unlocked as you play. See what there is to earn:
#'   achievements()
#' }
#' @export
achievements <- function() {
  game <- get_game(allow_over = TRUE)
  ui_say(paste(achievement_lines(game), collapse = "\n"))
  invisible(NULL)
}
