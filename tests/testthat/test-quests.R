new_quest_game <- function() Game$new(world = make_world())

test_that("only the main quest is visible at the start", {
  game <- new_quest_game()
  expect_named(game$visible_quests(), "Liberate Gwynedd")
})

test_that("the missing daughter quest runs hamlet -> body -> hamlet", {
  log <- local_ui()
  game <- new_quest_game()
  quest <- game$quests[["Missing daughter"]]

  game$visit_poi("Burned hamlet")
  expect_equal(quest$status, "Active")
  expect_true("Missing daughter" %in% names(game$visible_quests()))

  game$visit_poi("Burned hamlet")
  expect_equal(quest$status, "Active")
  expect_equal(game$player$gold, 0)

  game$visit_poi("Body of a soldier")
  expect_true(quest$locket_found)

  game$visit_poi("Burned hamlet")
  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, MISSING_DAUGHTER_REWARD)

  game$visit_poi("Burned hamlet")
  expect_equal(game$player$gold, MISSING_DAUGHTER_REWARD)
})

test_that("finding the body first lets the hamlet visit complete the quest", {
  local_ui()
  game <- new_quest_game()
  quest <- game$quests[["Missing daughter"]]

  game$visit_poi("Body of a soldier")
  expect_equal(quest$status, "Hidden")

  game$visit_poi("Burned hamlet")
  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, MISSING_DAUGHTER_REWARD)
})

test_that("the body can only be found once", {
  log <- local_ui()
  game <- new_quest_game()
  game$visit_poi("Body of a soldier")
  n_said <- length(log$said)
  game$visit_poi("Body of a soldier")
  expect_length(log$said, n_said)
})

test_that("unrelated points of interest do nothing", {
  log <- local_ui()
  game <- new_quest_game()
  game$visit_poi("Nowhere in particular")
  expect_equal(log$said, character())
})

test_that("quests() lists visible quests with their status", {
  log <- local_ui()
  local_game(new_quest_game())
  quests()
  expect_match(log$said, "Liberate Gwynedd", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("Missing daughter", log$said)))
})

test_that("quest state survives a to_list()/restore() round trip", {
  local_ui()
  game <- new_quest_game()
  game$visit_poi("Burned hamlet")
  game$visit_poi("Body of a soldier")

  copy <- new_quest_game()
  copy$quests[["Missing daughter"]]$restore(game$quests[["Missing daughter"]]$to_list())
  expect_equal(copy$quests[["Missing daughter"]]$status, "Active")
  expect_true(copy$quests[["Missing daughter"]]$locket_found)
})

test_that("the locket is an item: added at the body, once, with a notice", {
  log <- local_ui()
  game <- new_quest_game()

  game$visit_poi("Body of a soldier")
  expect_true("Locket" %in% game$player$items)
  expect_match(paste(log$said, collapse = "\n"), "Locket added to your pack")

  game$visit_poi("Body of a soldier")
  expect_equal(sum(game$player$items == "Locket"), 1L)
})

test_that("handing the locket to the father takes it out of the pack", {
  local_ui()
  game <- new_quest_game()
  game$visit_poi("Burned hamlet")
  game$visit_poi("Body of a soldier")
  expect_true("Locket" %in% game$player$items)

  game$visit_poi("Burned hamlet")

  expect_equal(game$quests[["Missing daughter"]]$status, "Complete")
  expect_false("Locket" %in% game$player$items)
})

test_that("a locket found first is also handed over in a single hamlet visit", {
  local_ui()
  game <- new_quest_game()
  game$visit_poi("Body of a soldier")
  game$visit_poi("Burned hamlet")
  expect_false("Locket" %in% game$player$items)
  expect_equal(game$player$gold, MISSING_DAUGHTER_REWARD)
})

test_that("saves from before the locket was an item still complete the quest", {
  local_ui()
  game <- new_quest_game()
  game$quests[["Missing daughter"]]$restore(list(status = "Active", locket_found = TRUE))
  expect_false("Locket" %in% game$player$items)

  game$visit_poi("Burned hamlet")

  expect_equal(game$quests[["Missing daughter"]]$status, "Complete")
})
