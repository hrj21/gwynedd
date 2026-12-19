# The real map, so that a few revealed tiles are nowhere near 90% of it.
ach_game <- function() Game$new()

ach <- function(id) ACHIEVEMENTS[[which(vapply(ACHIEVEMENTS, function(a) a$id, "") == id)]]

earned <- function(game, id) ach(id)$check(game)

test_that("every achievement is well formed", {
  ids <- vapply(ACHIEVEMENTS, function(a) a$id, "")
  names <- vapply(ACHIEVEMENTS, function(a) a$name, "")
  expect_false(anyDuplicated(ids) > 0L)
  expect_false(anyDuplicated(names) > 0L)
  for (a in ACHIEVEMENTS) {
    expect_true(nzchar(a$name) && nzchar(a$description), info = a$id)
    expect_true(is.function(a$check), info = a$id)
  }
  expect_true("Hey big spender" %in% names)
})

test_that("a new game has earned nothing, and no check errors", {
  game <- Game$new() # the real map and quests
  for (a in ACHIEVEMENTS) expect_false(isTRUE(a$check(game)), info = a$id)
})

test_that("every check can be evaluated on the real quests without error", {
  game <- Game$new()
  for (a in ACHIEVEMENTS) expect_no_error(a$check(game))
  for (a in ACHIEVEMENTS) if (!is.null(a$progress)) expect_no_error(a$progress(game))
})

# ---- the individual achievements ------------------------------------------------------

test_that("Hey big spender needs 300 gold spent in total, not lost or held", {
  game <- ach_game()
  player <- game$player
  player$gold <- 1000
  expect_false(earned(game, "big_spender"))

  player$lose_gold(400) # losing gold while fleeing is not spending
  expect_false(earned(game, "big_spender"))

  player$spend_gold(150)
  expect_false(earned(game, "big_spender"))
  player$spend_gold(150)
  expect_true(earned(game, "big_spender"))
  expect_equal(player$gold_spent, 300)
})

test_that("shopping counts as spending", {
  local_ui(menu = c(3L, 3L, 0L))
  game <- ach_game()
  game$player$gold <- 2 * WELDFAWR_PRICE + 10
  game$visit_poi("Trader") # two weldfawr
  expect_equal(game$player$gold_spent, 2 * WELDFAWR_PRICE)
})

test_that("the blacksmith, trader and the guards' bribe all count as spending", {
  local_ui()
  game <- ach_game()
  game$player$gold <- 150
  game$visit_poi("Copperopolis")
  game$visit_poi("Blacksmith")
  expect_equal(game$player$gold_spent, BRONZE_SWORD_COST)
})

test_that("Armed to the teeth needs both the steel sword and the iron armour", {
  game <- ach_game()
  game$player$add_item("Steel sword")
  expect_false(earned(game, "armed_to_the_teeth"))
  game$player$add_item("Iron armour")
  expect_true(earned(game, "armed_to_the_teeth"))
})

test_that("Cartographer needs 90% of the map revealed", {
  game <- ach_game()
  tiles <- game$world$tiles
  n <- nrow(tiles)

  game$world$tiles$seen[] <- FALSE
  game$world$tiles$seen[seq_len(ceiling(0.89 * n))] <- TRUE
  expect_false(earned(game, "cartographer"))

  game$world$tiles$seen[seq_len(ceiling(0.9 * n))] <- TRUE
  expect_true(earned(game, "cartographer"))
})

test_that("counters track kills, escapes, steps and level", {
  game <- ach_game()
  player <- game$player

  expect_false(earned(game, "first_blood"))
  player$kills <- 1L
  expect_true(earned(game, "first_blood"))
  expect_false(earned(game, "monster_hunter"))
  player$kills <- 25L
  expect_true(earned(game, "monster_hunter"))

  player$escapes <- 1L
  expect_true(earned(game, "live_to_fight"))

  player$steps <- 499L
  expect_false(earned(game, "footsore"))
  player$steps <- 500L
  expect_true(earned(game, "footsore"))

  player$level <- 4L
  expect_false(earned(game, "seasoned"))
  player$level <- 5L
  expect_true(earned(game, "seasoned"))
  expect_false(earned(game, "veteran"))
  player$level <- 10L
  expect_true(earned(game, "veteran"))
})

test_that("Moneybags counts gold carried at once", {
  game <- ach_game()
  game$player$gold <- 499
  expect_false(earned(game, "moneybags"))
  game$player$gold <- 500
  expect_true(earned(game, "moneybags"))
})

test_that("ring achievements", {
  game <- ach_game()
  expect_false(earned(game, "magic_touch"))
  game$player$add_item(RING_NAME)
  expect_true(earned(game, "magic_touch"))
  expect_false(earned(game, "jewellery_box"))
  game$player$add_item(CRACHACH_RING_NAME)
  expect_true(earned(game, "jewellery_box"))
})

test_that("quest achievements follow the quests", {
  game <- ach_game()
  expect_false(earned(game, "bronze_age"))
  game$quests[["The blacksmith's commission"]]$stage <- "iron"
  expect_true(earned(game, "bronze_age"))

  game$quests[["A bone for Gelert"]]$status <- "Complete"
  expect_true(earned(game, "good_boy"))
  game$quests[["A ball for the hamlet"]]$status <- "Complete"
  expect_true(earned(game, "try"))

  expect_false(earned(game, "giant_slayer"))
  game$quests[["Prove yourself"]]$cawrs_defeated <- CAWRS_REQUIRED
  expect_true(earned(game, "giant_slayer"))

  expect_false(earned(game, "break_the_seal"))
  siege <- game$quests[["Storm Conwy Castle"]]
  siege$shield_defeated <- TRUE
  siege$pike_defeated <- TRUE
  expect_true(earned(game, "break_the_seal"))

  expect_false(earned(game, "liberator"))
  game$quests[["Liberate Gwynedd"]]$status <- "Complete"
  expect_true(earned(game, "liberator"))
})

test_that("Gate crasher needs all three gates open", {
  game <- ach_game()
  expect_false(earned(game, "gate_crasher"))
  for (name in c("The southern gate", "The keystone", "Prove yourself")) {
    expect_false(earned(game, "gate_crasher"))
    game$quests[[name]]$open <- TRUE
  }
  expect_true(earned(game, "gate_crasher"))
})

test_that("Helping hand counts completed quests, and Everybody's friend needs every side quest", {
  game <- ach_game()
  expect_false(earned(game, "helping_hand"))
  for (name in c("Missing daughter", "A bone for Gelert", "A ball for the hamlet")) {
    game$quests[[name]]$status <- "Complete"
  }
  expect_true(earned(game, "helping_hand"))

  expect_false(earned(game, "everybodys_friend"))
  for (name in side_quest_names()) game$quests[[name]]$status <- "Complete"
  expect_true(earned(game, "everybodys_friend"))
})

# ---- unlocking and announcing --------------------------------------------------------------

test_that("update_achievements unlocks and announces once", {
  log <- local_ui()
  game <- ach_game()
  game$player$kills <- 1L

  game$update_achievements()
  expect_equal(game$unlocked, "first_blood")
  expect_equal(log$achieved, "first_blood")

  game$update_achievements()
  expect_equal(log$achieved, "first_blood") # not announced again
})

test_that("an unlocked achievement stays unlocked even if the condition lapses", {
  local_ui()
  game <- ach_game()
  game$player$gold <- 600
  game$update_achievements()
  expect_true("moneybags" %in% game$unlocked)

  game$player$gold <- 0
  game$update_achievements()
  expect_true("moneybags" %in% game$unlocked)
})

test_that("several achievements can unlock at once", {
  log <- local_ui()
  game <- ach_game()
  game$player$kills <- 25L
  game$player$level <- 5L
  game$update_achievements()
  expect_setequal(log$achieved, c("first_blood", "monster_hunter", "seasoned"))
})

test_that("taking a step unlocks achievements as they are earned", {
  log <- local_ui()
  local_rng(rep(FALSE, 5))
  game <- Game$new(world = make_world(matrix("Grass1", 3, 3), start = c(2L, 2L)))
  game$player$kills <- 1L

  game$move("north")

  expect_true("first_blood" %in% log$achieved)
  # a 3 x 3 map is fully revealed after one step, so this is earned too
  expect_true("cartographer" %in% log$achieved)
})

test_that("a fight that is won, escaped or lost updates the counters", {
  local_ui(menu = c(1L, 3L))
  local_rng(c(TRUE, TRUE))
  game <- ach_game()

  game$fight(make_enemy(health = 1))
  expect_equal(game$player$kills, 1L)

  game$fight(make_enemy(health = 9))
  expect_equal(game$player$escapes, 1L)
})

test_that("steps are counted only for moves that happen", {
  local_ui()
  local_rng(rep(FALSE, 5))
  game <- Game$new(world = make_world(matrix("Grass1", 3, 3), start = c(1L, 1L)))
  game$move("north") # blocked by the map edge
  game$move("east")
  expect_equal(game$player$steps, 1L)
})

test_that("using an item or levelling up checks achievements too", {
  log <- local_ui(menu = c(1L, 1L, 0L))
  game <- local_game(ach_game())
  game$player$kills <- 1L
  game$player$health <- 5

  use_item()
  expect_true("first_blood" %in% log$achieved)

  game$player$kills <- 25L
  game$player$level_ups <- 1L
  level_up()
  expect_true("monster_hunter" %in% log$achieved)
})

# ---- the achievements() screen ------------------------------------------------------------------

test_that("achievements() lists unlocked and locked achievements", {
  log <- local_ui()
  game <- local_game(ach_game())
  game$player$kills <- 1L
  game$update_achievements()

  achievements()

  text <- paste(log$said, collapse = "\n")
  expect_match(text, "Achievements: 1 of 21 unlocked")
  expect_match(text, "Unlocked (1)", fixed = TRUE)
  expect_match(text, "[x] ", fixed = TRUE)
  expect_match(text, "First blood")
  expect_match(text, "Locked (20)", fixed = TRUE)
  expect_match(text, "Hey big spender")
  expect_match(text, "[ ] ", fixed = TRUE)
})

test_that("locked achievements with a count show progress", {
  log <- local_ui()
  game <- local_game(ach_game())
  game$player$gold_spent <- 120
  game$player$kills <- 10L

  achievements()

  text <- paste(log$said, collapse = "\n")
  expect_match(text, "(120/300)", fixed = TRUE)
  expect_match(text, "(10/25)", fixed = TRUE)
  expect_match(text, "%/90%", fixed = TRUE)
})

test_that("hidden achievements are hidden until earned", {
  log <- local_ui()
  game <- local_game(ach_game())

  achievements()
  text <- paste(log$said, collapse = "\n")
  expect_match(text, "???", fixed = TRUE)
  expect_false(grepl("Liberator of Gwynedd", text))

  log$said <- character()
  game$quests[["Liberate Gwynedd"]]$status <- "Complete"
  game$update_achievements()
  achievements()
  text <- paste(log$said, collapse = "\n")
  expect_match(text, "Liberator of Gwynedd")
})

test_that("achievements() works after the game is over, and needs a game", {
  log <- local_ui()
  game <- local_game(ach_game())
  game$over <- TRUE
  expect_no_error(achievements())
  set_game(NULL)
  expect_error(achievements(), "No game in progress")
})

# ---- saving ---------------------------------------------------------------------------------------

test_that("unlocked achievements and counters survive saving and loading", {
  log <- local_ui()
  game <- local_game(ach_game())
  game$player$kills <- 25L
  game$player$gold_spent <- 120
  game$player$steps <- 33L
  game$player$escapes <- 2L
  game$update_achievements()

  path <- save_game("achieve", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  restored <- get_game()
  expect_setequal(restored$unlocked, game$unlocked)
  expect_equal(restored$player$kills, 25L)
  expect_equal(restored$player$gold_spent, 120)
  expect_equal(restored$player$steps, 33L)
  expect_equal(restored$player$escapes, 2L)
})

test_that("an older save is credited silently with what it has already earned", {
  log <- local_ui()
  game <- ach_game()
  game$player$add_item("Steel sword")
  game$player$add_item("Iron armour")
  saved <- game$to_list()
  saved$achievements <- NULL
  saved$player$kills <- NULL
  saved$player$steps <- NULL

  restored <- restore_game(saved)

  expect_true("armed_to_the_teeth" %in% restored$unlocked)
  expect_length(log$achieved, 0L) # no fanfare for old progress
  expect_equal(restored$player$kills, 0L)
})

test_that("a save that records no achievements is not credited twice", {
  log <- local_ui()
  game <- ach_game()
  saved <- game$to_list()
  restored <- restore_game(saved)
  expect_equal(restored$unlocked, character())
})
