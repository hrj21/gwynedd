north_game <- function() Game$new()

north <- function(game) game$quests[["Prove yourself"]]

test_that("each gate sits on its own bridge of the expected length", {
  world <- World$new()
  gate <- NorthGate$new()
  size <- function(poi, gate_obj) {
    i <- which(world$tiles$poi == poi)
    length(gate_obj$.__enclos_env__$private$bridge_cells(
      world, c(world$tiles$row[[i]], world$tiles$col[[i]])
    ))
  }
  expect_equal(size("N Bridge to camp", NorthGate$new()), 4L)
  expect_equal(size("S Bridge to camp", SouthGate$new()), 4L)
  expect_equal(size("Bridge to Yr Eryri", EryriGate$new()), 3L)
})

test_that("a Cawr is found on icy ground, where Yr Eryri is", {
  encounters <- read_table("encounters.csv")
  expect_true("Cawr" %in% encounters$enemy[encounters$group == "Ice"])
  expect_true("Cawr" %in% read_table("enemies.csv")$name)
})

test_that("the first attempt at the gate starts the quest and sets the challenge", {
  log <- local_ui()
  game <- north_game()
  game$world$move_to(7L, 12L)

  expect_false(game$move("east"))

  expect_equal(game$world$pos, c(7L, 12L))
  expect_equal(north(game)$status, "Active")
  expect_true("Prove yourself" %in% names(game$visible_quests()))
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "three Cawrs")
  expect_match(said, "Yr Eryri")
  expect_match(said, "Coch")
  expect_match(said, "Gwyn")
  expect_match(said, "Quest added")
})

test_that("the gate cannot be bypassed from the banks beside it", {
  local_ui()
  game <- north_game()

  # the land pocket at (8,14) touches several bridge tiles
  game$world$move_to(8L, 14L)
  expect_false(game$move("north"))
  expect_false(game$move("northwest"))
  expect_false(game$move("northeast"))
  expect_equal(game$world$pos, c(8L, 14L))

  game$world$move_to(8L, 13L)
  expect_false(game$move("northeast"))
  game$world$move_to(6L, 13L)
  expect_false(game$move("southeast"))
  expect_false(game$move("south"))
  expect_equal(game$world$pos, c(6L, 13L))
})

test_that("ordinary movement near the gate is unaffected", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- north_game()

  game$world$move_to(8L, 13L)
  expect_true(game$move("east"))      # onto the pocket at (8,14)
  expect_true(game$move("southwest")) # and off again
  expect_true(game$move("north"))
})

test_that("later attempts get a reminder, not the whole speech", {
  log <- local_ui()
  game <- north_game()
  game$world$move_to(7L, 12L)
  game$move("east")
  first <- length(log$said)

  game$move("east")

  expect_gt(length(log$said), first)
  expect_lt(length(log$said) - first, 3L)
})

# Defeat `n` Cawrs in a row (each needs a menu answer of "attack" and a hit).
beat_cawrs <- function(game, n) {
  for (i in seq_len(n)) game$fight(make_enemy(name = "Cawr", health = 1))
}

test_that("each Cawr defeated is counted, but other enemies are not", {
  local_ui(menu = rep(1L, 6))
  local_rng(rep(TRUE, 6))
  game <- north_game()
  quest <- north(game)

  game$fight(make_enemy(name = "Gwyllgi"))
  expect_equal(quest$cawrs_defeated, 0L)

  beat_cawrs(game, 1L)
  expect_equal(quest$cawrs_defeated, 1L)
  expect_false(quest$trial_passed())

  beat_cawrs(game, 1L)
  expect_equal(quest$cawrs_defeated, 2L)
  expect_false(quest$trial_passed())

  beat_cawrs(game, 1L)
  expect_equal(quest$cawrs_defeated, CAWRS_REQUIRED)
  expect_true(quest$trial_passed())
})

test_that("the count stops at the requirement", {
  local_ui(menu = rep(1L, 5))
  local_rng(rep(TRUE, 5))
  game <- north_game()
  beat_cawrs(game, 5L)
  expect_equal(north(game)$cawrs_defeated, CAWRS_REQUIRED)
})

test_that("fleeing a Cawr does not count", {
  local_ui(menu = 3L)
  local_rng(TRUE)
  game <- north_game()
  game$fight(make_enemy(name = "Cawr", health = 5))
  expect_equal(north(game)$cawrs_defeated, 0L)
})

test_that("dying to a Cawr does not count", {
  local_ui(menu = 1L)
  local_rng(c(TRUE, TRUE))
  game <- north_game()
  game$player$health <- 1
  game$fight(make_enemy(name = "Cawr", health = 5, strength = 3))
  expect_equal(north(game)$cawrs_defeated, 0L)
})

test_that("one or two Cawrs are not enough to open the gate", {
  log <- local_ui(menu = rep(1L, 2))
  local_rng(rep(TRUE, 2))
  game <- north_game()
  game$world$move_to(7L, 12L)
  game$move("east") # starts the quest
  beat_cawrs(game, 2L)
  log$said <- character()

  expect_false(game$move("east"))

  expect_false(north(game)$open)
  expect_equal(game$world$pos, c(7L, 12L))
  expect_match(paste(log$said, collapse = "\n"), "2 of 3 Cawrs")
})

test_that("with three Cawrs defeated the gate opens and can be crossed freely", {
  log <- local_ui(menu = rep(1L, 3))
  local_rng(c(rep(TRUE, 3), rep(FALSE, 20))) # three winning hits, then no ambushes
  game <- north_game()
  game$world$move_to(7L, 12L)
  game$move("east") # starts the quest
  beat_cawrs(game, 3L)

  expect_true(game$move("east"))

  expect_equal(game$world$pos, c(7L, 13L))
  expect_true(north(game)$open)
  expect_equal(north(game)$status, "Complete")
  expect_match(paste(log$said, collapse = "\n"), "Quest complete")

  expect_true(game$move("east"))
  expect_true(game$move("west"))
  game$world$move_to(8L, 14L)
  expect_true(game$move("north"))
})

test_that("Cawrs beaten before meeting the gargoyles still count", {
  local_ui(menu = rep(1L, 3))
  local_rng(c(rep(TRUE, 3), rep(FALSE, 20))) # three winning hits, then no ambushes
  game <- north_game()
  beat_cawrs(game, 3L)
  expect_equal(north(game)$status, "Hidden")

  game$world$move_to(7L, 12L)
  expect_true(game$move("east"))

  expect_true(north(game)$open)
  expect_equal(north(game)$status, "Complete")
})

test_that("progress is reported while the quest is active, and in the quest log", {
  log <- local_ui(menu = rep(1L, 3))
  local_rng(rep(TRUE, 3))
  game <- north_game()
  game$world$move_to(7L, 12L)
  game$move("east")

  beat_cawrs(game, 1L)
  expect_true(any(grepl("1 of 3 Cawrs", log$said)))
  expect_match(north(game)$description, "Defeated so far: 1 of 3")

  beat_cawrs(game, 2L)
  expect_true(any(grepl("proved yourself", log$said)))
})

test_that("nothing is announced for Cawrs beaten before the quest is active", {
  log <- local_ui(menu = 1L)
  local_rng(TRUE)
  game <- north_game()
  beat_cawrs(game, 1L)
  expect_false(any(grepl("of 3 Cawrs", log$said)))
})

test_that("north gate state survives saving and loading", {
  local_ui(menu = rep(1L, 2))
  local_rng(rep(TRUE, 4))
  game <- local_game(north_game())
  game$world$move_to(7L, 12L)
  game$move("east")
  beat_cawrs(game, 2L)

  path <- save_game("north", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  quest <- north(get_game())
  expect_equal(quest$status, "Active")
  expect_equal(quest$cawrs_defeated, 2L)
  expect_match(quest$description, "2 of 3")
  expect_true(quest$met)
  expect_false(quest$open)
})

test_that("the three gates do not interfere with each other", {
  local_ui()
  game <- north_game()
  # the southern gate is untouched by the north gate's state
  quest <- north(game)
  quest$cawrs_defeated <- CAWRS_REQUIRED
  game$world$move_to(24L, 26L)
  expect_false(game$move("north"))
  # and the Yr Eryri gate still wants its keystone
  game$world$move_to(13L, 4L)
  expect_false(game$move("north"))
})

test_that("a save from the one-Cawr version of the quest counts as complete", {
  quest <- NorthGate$new()
  quest$restore(list(status = "Active", open = FALSE, met = TRUE, cawr_defeated = TRUE))
  expect_true(quest$trial_passed())
})
