# A bridge running north-south along column 3, with its gate at the south end
# (row 3). Land at (3,2) lets a diagonal step slip past the gate, as on the
# real map. Rows 4-5 are open ground to the south.
bridge_types <- function() {
  types <- matrix("Water", 5, 5)
  types[1:3, 3] <- "Bridge"
  types[3, 2]   <- "Grass1"
  types[4:5, ]  <- "Grass1"
  types
}

gate_game <- function(poi, start) {
  Game$new(world = make_world(bridge_types(), start = start, pois = stats::setNames(list(c(3L, 3L)), poi)))
}

south_game <- function(start) gate_game("S Bridge to camp", start)
eryri_game <- function(start) gate_game("Bridge to Yr Eryri", start)

# ---- the real map ----------------------------------------------------------

test_that("both gates sit on bridge tiles, with the expected approaches", {
  world <- World$new()
  for (poi in c("S Bridge to camp", "Bridge to Yr Eryri")) {
    i <- which(world$tiles$poi == poi)
    expect_equal(world$tiles$type[[i]], "Bridge", info = poi)
  }
  gates <- read_table("pois.csv")
  expect_equal(gates[gates$name == "S Bridge to camp", c("row", "col")], data.frame(row = 23L, col = 26L), ignore_attr = TRUE)
  expect_equal(gates[gates$name == "Bridge to Yr Eryri", c("row", "col")], data.frame(row = 12L, col = 4L), ignore_attr = TRUE)
})

test_that("the real southern gate opens only from the north", {
  local_ui()
  local_rng(rep(FALSE, 20)) # no ambushes on open ground
  game <- Game$new()

  game$world$move_to(24L, 26L)
  expect_false(game$move("north"))
  expect_equal(game$world$pos, c(24L, 26L))

  game$world$move_to(23L, 25L)
  expect_false(game$move("northeast"))
  expect_equal(game$world$pos, c(23L, 25L))
  expect_false(game$move("east"))

  game$world$move_to(22L, 26L)
  expect_true(game$move("south"))
  expect_equal(game$world$pos, c(23L, 26L))

  expect_true(game$move("south"))
  expect_equal(game$world$pos, c(24L, 26L))
  expect_true(game$move("north"))
})

test_that("the real Yr Eryri gate stays shut until the keystone is brought", {
  local_ui()
  local_rng(rep(FALSE, 20)) # no ambushes on open ground
  game <- Game$new()

  game$world$move_to(13L, 4L)
  expect_false(game$move("north"))
  game$world$move_to(12L, 5L)
  expect_false(game$move("northwest"))
  expect_false(game$move("west"))
  expect_equal(game$world$pos, c(12L, 5L))

  game$player$add_item("Keystone")
  game$world$move_to(13L, 4L)
  expect_true(game$move("north"))
  expect_equal(game$world$pos, c(12L, 4L))
  expect_true(game$move("north"))
})

# ---- the southern gate -----------------------------------------------------

test_that("the southern gate is not shown in the quest log", {
  game <- south_game(c(4L, 3L))
  expect_false("The southern gate" %in% names(game$visible_quests()))
})

test_that("approaching the southern gate from the south is blocked by Coch and Gwyn", {
  log <- local_ui()
  game <- south_game(c(4L, 3L))

  expect_false(game$move("north"))
  expect_equal(game$world$pos, c(4L, 3L))
  expect_false(game$quests[["The southern gate"]]$open)
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "Coch")
  expect_match(said, "Gwyn")
  expect_match(said, "only opens from the other side")
  expect_equal(log$redraws, 0L)
})

test_that("diagonal steps towards the gate from the south are blocked too", {
  local_ui()
  game <- south_game(c(4L, 2L))

  expect_false(game$move("northeast"))
  expect_equal(game$world$pos, c(4L, 2L))
})

test_that("sneaking past the gate along the bank is blocked in both directions", {
  local_ui()
  game <- south_game(c(3L, 2L))
  expect_false(game$move("northeast"))
  expect_equal(game$world$pos, c(3L, 2L))
  expect_false(game$move("east"))

  game$world$move_to(2L, 3L)
  expect_false(game$move("southwest")) # (3,2)
  expect_equal(game$world$pos, c(2L, 3L))
})

test_that("later attempts at the closed gate get shorter remarks", {
  log <- local_ui()
  game <- south_game(c(4L, 3L))
  game$move("north")
  first <- length(log$said)

  game$move("north")

  expect_length(log$said, first + 1L)
  expect_false(grepl("brings|pale, flaking slate", log$said[[length(log$said)]]))
})

test_that("walking into the gate from the north opens it for good", {
  log <- local_ui()
  local_rng(rep(FALSE, 20)) # no ambushes on open ground
  game <- south_game(c(2L, 3L))

  expect_true(game$move("south"))
  expect_equal(game$world$pos, c(3L, 3L))
  expect_true(game$quests[["The southern gate"]]$open)
  expect_match(paste(log$said, collapse = "\n"), "came from the north")

  # now free from every direction
  expect_true(game$move("south"))
  expect_true(game$move("north"))
  game$world$move_to(4L, 2L)
  expect_true(game$move("northeast"))
  game$world$move_to(3L, 2L)
  expect_true(game$move("northeast"))
})

test_that("the southern gate stays open after saving and loading", {
  local_ui()
  local_rng(rep(FALSE, 20)) # no ambushes on open ground
  game <- local_game(south_game(c(2L, 3L)))
  game$move("south")

  path <- save_game("gate", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  expect_true(get_game()$quests[["The southern gate"]]$open)
  expect_true(get_game()$quests[["The southern gate"]]$met)
})

# ---- the Yr Eryri gate and its keystone -----------------------------------

test_that("the first attempt at the Yr Eryri gate starts the keystone quest", {
  log <- local_ui()
  game <- eryri_game(c(4L, 3L))
  quest <- game$quests[["The keystone"]]

  expect_equal(quest$status, "Hidden")
  expect_false(game$move("north"))

  expect_equal(quest$status, "Active")
  expect_true("The keystone" %in% names(game$visible_quests()))
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "Ogofau caves")
  expect_match(said, "Coch")
  expect_match(said, "Gwyn")
  expect_match(said, "Quest added")
})

test_that("the Yr Eryri gate is shut from the north as well", {
  local_ui()
  game <- eryri_game(c(2L, 3L))
  expect_false(game$move("south"))
  expect_equal(game$world$pos, c(2L, 3L))
})

test_that("repeat attempts without the keystone remind the player", {
  log <- local_ui()
  game <- eryri_game(c(4L, 3L))
  game$move("north")
  first <- length(log$said)

  game$move("north")

  expect_gt(length(log$said), first)
  expect_equal(game$quests[["The keystone"]]$status, "Active")
})

test_that("the keystone is found in the caves, once, even before the quest", {
  local_ui()
  game <- eryri_game(c(4L, 3L))

  game$visit_poi("Ogofau caves")
  expect_true("Keystone" %in% game$player$items)
  expect_equal(game$quests[["The keystone"]]$status, "Hidden")

  game$visit_poi("Ogofau caves")
  expect_equal(sum(game$player$items == "Keystone"), 1L)
})

test_that("bringing the keystone opens the gate, uses it up, and completes the quest", {
  log <- local_ui()
  local_rng(rep(FALSE, 20)) # no ambushes on open ground
  game <- eryri_game(c(4L, 3L))
  game$move("north") # starts the quest
  game$visit_poi("Ogofau caves")

  expect_true(game$move("north"))

  quest <- game$quests[["The keystone"]]
  expect_equal(game$world$pos, c(3L, 3L))
  expect_true(quest$open)
  expect_equal(quest$status, "Complete")
  expect_false("Keystone" %in% game$player$items)
  expect_match(paste(log$said, collapse = "\n"), "Quest complete")

  # free passage from then on, including past the bank
  expect_true(game$move("north"))
  expect_true(game$move("south"))
  expect_true(game$move("south"))
  game$world$move_to(3L, 2L)
  expect_true(game$move("northeast"))
})

test_that("the keystone also opens the gate when the quest was never started", {
  local_ui()
  local_rng(rep(FALSE, 20)) # no ambushes on open ground
  game <- eryri_game(c(4L, 3L))
  game$visit_poi("Ogofau caves")

  expect_true(game$move("north"))

  expect_equal(game$quests[["The keystone"]]$status, "Complete")
  expect_true(game$quests[["The keystone"]]$open)
})

test_that("the keystone does nothing at the southern gate", {
  local_ui()
  game <- south_game(c(4L, 3L))
  game$player$add_item("Keystone")
  expect_false(game$move("north"))
  expect_true("Keystone" %in% game$player$items)
})

test_that("keystone quest state survives saving and loading", {
  local_ui()
  game <- local_game(eryri_game(c(4L, 3L)))
  game$move("north")
  game$visit_poi("Ogofau caves")

  path <- save_game("keystone", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  quest <- get_game()$quests[["The keystone"]]
  expect_equal(quest$status, "Active")
  expect_true(quest$keystone_found)
  expect_true(quest$met)
  expect_false(quest$open)
})
