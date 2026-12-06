hound_game <- function() Game$new(world = make_world())

hound_quest <- function(game) game$quests[["A bone for Gelert"]]

test_that("the first visit to Caernarfon starts the quest and hands over a bone", {
  log <- local_ui()
  game <- hound_game()

  game$visit_poi("Caernarfon City")

  expect_equal(hound_quest(game)$status, "Active")
  expect_true("Bone" %in% game$player$items)
  expect_match(paste(log$said, collapse = "\n"), "tafern")
  expect_true(hound_quest(game)$name %in% vapply(game$visible_quests(), function(q) q$name, ""))
})

test_that("the grave does nothing until the quest is active", {
  log <- local_ui()
  game <- hound_game()
  game$visit_poi("Grave of Gelert")
  expect_equal(log$said, character())
  expect_false(hound_quest(game)$bone_left)
})

test_that("leaving the bone on the grave takes it from the pack, once", {
  local_ui()
  game <- hound_game()
  game$visit_poi("Caernarfon City")

  game$visit_poi("Grave of Gelert")
  expect_true(hound_quest(game)$bone_left)
  expect_false("Bone" %in% game$player$items)
  expect_equal(hound_quest(game)$status, "Active")

  game$visit_poi("Grave of Gelert")
  expect_true(hound_quest(game)$bone_left)
})

test_that("returning without leaving the bone repeats the request", {
  log <- local_ui()
  game <- hound_game()
  game$visit_poi("Caernarfon City")
  log$said <- character()

  game$visit_poi("Caernarfon City")

  expect_match(paste(log$said, collapse = "\n"), "bone is")
  expect_equal(hound_quest(game)$status, "Active")
  expect_equal(game$player$gold, 0)
})

test_that("completing the quest pays 20 gold, 2 healing cawls and a weldfawr", {
  local_ui()
  game <- hound_game()
  game$visit_poi("Caernarfon City")
  game$visit_poi("Grave of Gelert")
  before <- game$player$items

  game$visit_poi("Caernarfon City")

  expect_equal(hound_quest(game)$status, "Complete")
  expect_equal(game$player$gold, HOUND_REWARD_GOLD)
  expect_equal(sum(game$player$items == "Healing cawl"), sum(before == "Healing cawl") + 2L)
  expect_equal(sum(game$player$items == "Weldfawr"), 1L)

  game$visit_poi("Caernarfon City")
  expect_equal(game$player$gold, HOUND_REWARD_GOLD)
  expect_equal(sum(game$player$items == "Weldfawr"), 1L)
})

test_that("Caernarfon is described as a refuge on every visit", {
  log <- local_ui()
  game <- hound_game()
  game$visit_poi("Caernarfon City")
  game$visit_poi("Caernarfon City")
  expect_equal(sum(log$said == poi_description("Caernarfon City")), 2L)
})

test_that("only points of interest with a description are described", {
  expect_null(poi_description("Conwy Castle"))
  expect_null(poi_description("No such place"))
  expect_match(poi_description("Caernarfon City"), "refugees")
})

test_that("hound quest state survives a save and load", {
  local_ui()
  game <- local_game(hound_game())
  game$visit_poi("Caernarfon City")
  game$visit_poi("Grave of Gelert")

  path <- save_game("hound", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  quest <- hound_quest(get_game())
  expect_equal(quest$status, "Active")
  expect_true(quest$bone_left)
})

test_that("the player starts with three healing cawls", {
  expect_equal(sum(Player$new()$items == "Healing cawl"), 3L)
})

test_that("reveal_disc uncovers a 7 x 7 block without its corners", {
  world <- make_world(matrix("Grass1", 9, 9), start = c(5L, 5L))
  world$tiles$seen[] <- FALSE

  newly <- world$reveal_disc(5L, 5L, WELDFAWR_RADIUS)

  seen <- matrix(world$tiles$seen, 9, 9, byrow = TRUE)
  expect_equal(newly, 37L)
  expect_equal(rowSums(seen)[2:8], c(3, 5, 7, 7, 7, 5, 3))
  expect_false(any(seen[1, ]) || any(seen[9, ]))
  expect_false(seen[2, 2] || seen[8, 8])
})

test_that("reveal_disc is clipped at the map edge and reports only new tiles", {
  world <- make_world(matrix("Grass1", 9, 9), start = c(1L, 1L))
  expect_gt(world$reveal_disc(1L, 1L, WELDFAWR_RADIUS), 0L)
  expect_equal(world$reveal_disc(1L, 1L, WELDFAWR_RADIUS), 0L)
})

test_that("drinking weldfawr reveals the surroundings and is consumed", {
  log <- local_ui(menu = 1L)
  game <- Game$new(world = make_world(matrix("Grass1", 9, 9), start = c(5L, 5L)))
  game$player$items <- "Weldfawr"

  expect_true(use_item_menu(game$player, game))

  expect_equal(sum(game$world$tiles$seen), 37L)
  expect_length(game$player$items, 0L)
})

test_that("weldfawr is kept when it would reveal nothing new", {
  local_ui(menu = c(1L, 0L))
  game <- Game$new(world = make_world(matrix("Grass1", 9, 9), start = c(5L, 5L)))
  game$world$tiles$seen[] <- TRUE
  game$player$items <- "Weldfawr"

  expect_false(use_item_menu(game$player, game))
  expect_equal(game$player$items, "Weldfawr")
})

test_that("weldfawr is not consumed when no game is available", {
  local_ui(menu = c(1L, 0L))
  player <- Player$new()
  player$items <- "Weldfawr"
  expect_false(use_item_menu(player))
  expect_equal(player$items, "Weldfawr")
})

test_that("weldfawr can be drunk in a fight and the enemy then responds", {
  local_ui(menu = c(2L, 1L, 3L))
  # enemy misses after the potion; player hits and kills
  local_rng(c(FALSE, TRUE))
  game <- Game$new(world = make_world(matrix("Grass1", 9, 9), start = c(5L, 5L)))
  game$player$items <- "Weldfawr"

  Combat$new(game$player, make_enemy(health = 1), game = game)$run()

  expect_length(game$player$items, 0L)
  expect_gt(sum(game$world$tiles$seen), 9L)
})
