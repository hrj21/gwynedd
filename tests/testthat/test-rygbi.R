# A game where the missing daughter quest has been resolved, so Tomos is
# willing to come forward.
rygbi_game <- function() {
  game <- Game$new(world = make_world())
  daughter <- game$quests[["Missing daughter"]]
  daughter$status <- "Complete"
  game
}

# A game in which the daughter quest is still unresolved.
grieving_game <- function() Game$new(world = make_world())

rygbi <- function(game) game$quests[["A ball for the hamlet"]]

test_that("the abandoned pitch is a marked point of interest on open ground", {
  world <- World$new()
  i <- which(world$tiles$poi == "Abandoned pitch")
  expect_length(i, 1L)
  expect_false(world$tiles$group[[i]] == "Water")
  expect_false(is.na(world$tiles$symbol[[i]]))
  expect_equal(c(world$tiles$row[[i]], world$tiles$col[[i]]), c(25L, 16L))
})

test_that("the first hamlet visit introduces Tomos Jones and starts the quest", {
  log <- local_ui()
  game <- rygbi_game()

  game$visit_poi("Burned hamlet")

  expect_equal(rygbi(game)$status, "Active")
  expect_true("A ball for the hamlet" %in% names(game$visible_quests()))
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "Tomos Jones")
  expect_match(said, "it's not unusual", ignore.case = TRUE)
  expect_match(said, "Quest added")
})

test_that("Tomos stays away while the daughter quest is unresolved", {
  log <- local_ui()
  game <- grieving_game()

  game$visit_poi("Burned hamlet") # the father asks for help
  game$visit_poi("Burned hamlet") # no news yet

  expect_equal(game$quests[["Missing daughter"]]$status, "Active")
  expect_equal(rygbi(game)$status, "Hidden")
  expect_false(any(grepl("Tomos", log$said)))
  expect_false("A ball for the hamlet" %in% names(game$visible_quests()))
})

test_that("Tomos comes forward as soon as the daughter quest is completed", {
  log <- local_ui()
  game <- grieving_game()
  game$visit_poi("Burned hamlet")
  game$visit_poi("Body of a soldier")
  expect_equal(rygbi(game)$status, "Hidden")

  game$visit_poi("Burned hamlet") # the father is given the locket

  expect_equal(game$quests[["Missing daughter"]]$status, "Complete")
  expect_equal(game$player$gold, MISSING_DAUGHTER_REWARD)
  expect_equal(rygbi(game)$status, "Active")
  expect_true(any(grepl("Tomos Jones", log$said)))
})

test_that("a ball found early does nothing until the daughter quest is complete", {
  local_ui()
  game <- grieving_game()
  game$visit_poi("Abandoned pitch")

  game$visit_poi("Burned hamlet")

  expect_equal(rygbi(game)$status, "Hidden")
  expect_true("Rygbi ball" %in% game$player$items)
  expect_false(RING_NAME %in% game$player$items)
})

test_that("the ball is found at the pitch, once, even before the quest", {
  local_ui()
  game <- rygbi_game()

  game$visit_poi("Abandoned pitch")
  expect_true("Rygbi ball" %in% game$player$items)
  expect_equal(rygbi(game)$status, "Hidden")

  game$visit_poi("Abandoned pitch")
  expect_equal(sum(game$player$items == "Rygbi ball"), 1L)
})

test_that("without the ball Tomos just repeats his request", {
  log <- local_ui()
  game <- rygbi_game()
  game$visit_poi("Burned hamlet")
  log$said <- character()

  game$visit_poi("Burned hamlet")

  expect_gt(length(log$said), 0L)
  expect_false(RING_NAME %in% game$player$items)
  expect_equal(rygbi(game)$status, "Active")
})

test_that("returning the ball gives the Ring of Iechyd da, already on", {
  log <- local_ui()
  game <- rygbi_game()
  game$visit_poi("Burned hamlet")
  game$visit_poi("Abandoned pitch")

  game$visit_poi("Burned hamlet")

  player <- game$player
  expect_equal(rygbi(game)$status, "Complete")
  expect_true(RING_NAME %in% player$items)
  expect_true(player$is_wearing(RING_NAME))
  expect_false("Rygbi ball" %in% player$items)
  expect_match(paste(log$said, collapse = "\n"), "Quest complete")
})

test_that("bringing the ball on the first visit finishes the quest in one go", {
  local_ui()
  game <- rygbi_game()
  game$visit_poi("Abandoned pitch")

  game$visit_poi("Burned hamlet")

  expect_equal(rygbi(game)$status, "Complete")
  expect_true(RING_NAME %in% game$player$items)
})

test_that("the ring is only given once", {
  local_ui()
  game <- rygbi_game()
  game$visit_poi("Burned hamlet")
  game$visit_poi("Abandoned pitch")
  game$visit_poi("Burned hamlet")
  game$visit_poi("Burned hamlet")
  expect_equal(sum(game$player$items == RING_NAME), 1L)
})

test_that("the quest log shows progress and completion", {
  local_ui()
  game <- rygbi_game()
  game$visit_poi("Burned hamlet")
  expect_match(rygbi(game)$description, "lost rygbi ball")
  game$visit_poi("Abandoned pitch")
  game$visit_poi("Burned hamlet")
  expect_match(rygbi(game)$description, "Ring of Iechyd da")
})

test_that("rygbi quest state survives saving and loading", {
  local_ui()
  game <- local_game(rygbi_game())
  game$visit_poi("Burned hamlet")
  game$visit_poi("Abandoned pitch")

  path <- save_game("rygbi", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  quest <- rygbi(get_game())
  expect_equal(quest$status, "Active")
  expect_true(quest$ball_found)
  expect_true("Rygbi ball" %in% get_game()$player$items)
})
