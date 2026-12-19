test_that("get_item knows every item the player starts with", {
  for (name in Player$new()$items) expect_s3_class(get_item(name), "Item")
  expect_error(get_item("Dragon egg"), "Unknown item")
})

test_that("healing cawl is kept when already at full health", {
  local_ui(menu = c(1L, 0L))
  player <- Player$new()

  expect_false(use_item_menu(player))
  expect_equal(sum(player$items == "Healing cawl"), START_CAWLS)
})

test_that("healing cawl heals up to the maximum and is consumed", {
  log <- local_ui(menu = 1L)
  player <- Player$new()
  player$health <- 8

  expect_true(use_item_menu(player))
  expect_equal(player$health, 10)
  expect_equal(sum(player$items == "Healing cawl"), START_CAWLS - 1L)
  expect_match(paste(log$said, collapse = "\n"), "You healed 2 points")
})

test_that("use_item_menu copes with having nothing usable", {
  log <- local_ui()
  player <- Player$new()
  player$items <- "Rusty sword"

  expect_false(use_item_menu(player))
  expect_match(log$said, "no usable items")
})

test_that("non-usable items are not offered", {
  expect_equal(usable_items(Player$new()), rep("Healing cawl", START_CAWLS))
})

test_that("count_labels groups duplicates", {
  expect_equal(count_labels(c("A", "B", "A")), c("A (x2)", "B"))
})

test_that("use_item() redraws the map only when something was used", {
  log <- local_ui(menu = 0L)
  game <- local_game(Game$new(world = make_world()))
  use_item()
  expect_equal(log$redraws, 0L)

  log <- local_ui(menu = 1L)
  game$player$health <- 5
  use_item()
  expect_equal(log$redraws, 1L)
})

test_that("inventory() lists gold and items", {
  log <- local_ui()
  local_game(Game$new(world = make_world()))
  inventory()
  expect_match(log$said[[1L]], "Gold: 0")
  expect_match(log$said[[2L]], paste0("Healing cawl (x", START_CAWLS, ")"), fixed = TRUE)
})

test_that("level_up() spends level-ups until cancelled", {
  log <- local_ui(menu = c(2L, 0L))
  game <- local_game(Game$new(world = make_world()))
  game$player$level_ups <- 2L

  level_up()

  expect_equal(game$player$strength, 2L)
  expect_equal(game$player$max_health, 11)
  expect_equal(game$player$level_ups, 1L)
  expect_match(paste(log$said, collapse = "\n"), "Level-up cancelled")
})

test_that("level_up() does nothing without level-ups", {
  log <- local_ui()
  local_game(Game$new(world = make_world()))
  level_up()
  expect_match(log$said, "not leveled up")
})

test_that("only healing items report health and armour afterwards", {
  log <- local_ui(menu = 1L)
  player <- Player$new()
  player$health <- 5
  use_item_menu(player)
  expect_match(paste(log$said, collapse = "\n"), "You now have")

  log <- local_ui(menu = 1L)
  game <- Game$new(world = make_world(matrix("Grass1", 9, 9), start = c(5L, 5L)))
  game$player$items <- "Weldfawr"
  use_item_menu(game$player, game)
  expect_false(grepl("You now have", paste(log$said, collapse = "\n")))
})
