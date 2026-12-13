ring_game <- function(health = 5) {
  game <- Game$new(world = make_world(matrix("Grass1", 9, 9), start = c(5L, 5L)))
  game$player$items <- c(game$player$items, RING_NAME)
  game$player$health <- health
  game
}

test_that("the ring is a usable item that is put on and taken off, not used up", {
  log <- local_ui(menu = c(1L, 1L))
  player <- Player$new()
  player$items <- RING_NAME

  expect_true(use_item_menu(player))
  expect_true(player$is_wearing(RING_NAME))
  expect_equal(player$items, RING_NAME)

  expect_true(use_item_menu(player))
  expect_false(player$is_wearing(RING_NAME))
  expect_equal(player$items, RING_NAME)
  expect_match(paste(log$said, collapse = "\n"), "slip the Ring of Iechyd da off")
})

test_that("worn items are marked in the use menu and the inventory", {
  log <- local_ui(menu = 0L)
  game <- local_game(ring_game())
  game$player$wear(RING_NAME)

  use_item()
  expect_true(any(grepl("Ring of Iechyd da (worn)", log$menus[[1L]], fixed = TRUE)))

  inventory()
  expect_match(paste(log$said, collapse = "\n"), "Ring of Iechyd da (worn)", fixed = TRUE)
})

test_that("an unworn ring does nothing", {
  player <- Player$new()
  player$items <- RING_NAME
  player$health <- 5
  for (i in 1:6) player$on_step()
  expect_equal(player$health, 5)
})

test_that("a worn ring heals one health every two steps", {
  player <- Player$new()
  player$items <- RING_NAME
  player$health <- 3
  player$wear(RING_NAME)

  healed <- vapply(1:6, function(i) player$on_step(), numeric(1))

  expect_equal(healed, c(0, 1, 0, 1, 0, 1))
  expect_equal(player$health, 6)
})

test_that("ring healing never exceeds maximum health", {
  player <- Player$new()
  player$items <- RING_NAME
  player$health <- 9
  player$wear(RING_NAME)
  for (i in 1:10) player$on_step()
  expect_equal(player$health, player$max_health)
})

test_that("walking while wearing the ring heals, and blocked moves do not count", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- ring_game()
  game$player$wear(RING_NAME)

  game$move("north")
  expect_equal(game$player$health, 5)
  game$move("north")
  expect_equal(game$player$health, 6)
  game$move("east")
  game$move("east")
  expect_equal(game$player$health, 7)
})

test_that("diagonal steps count as one square each", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- ring_game()
  game$player$wear(RING_NAME)
  game$move("northeast")
  game$move("northeast")
  expect_equal(game$player$health, 6)
})

test_that("steps into walls and water are not counted", {
  local_ui()
  types <- matrix("Grass1", 3, 3)
  types[1, 2] <- "Water"
  game <- Game$new(world = make_world(types, start = c(2L, 2L)))
  game$player$items <- RING_NAME
  game$player$health <- 5
  game$player$wear(RING_NAME)

  game$move("north")
  game$move("north")
  expect_equal(game$player$health, 5)
  expect_equal(game$player$ring_steps, 0L)
})

test_that("walking without the ring heals nothing", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- ring_game()
  for (i in 1:4) game$move("north")
  expect_equal(game$player$health, 5)
})

test_that("taking the ring off stops the healing and resets the count", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- ring_game()
  game$player$wear(RING_NAME)
  game$move("north")
  game$player$unwear(RING_NAME)
  game$move("north")
  game$move("north")
  expect_equal(game$player$health, 5)

  game$player$wear(RING_NAME)
  game$move("south")
  expect_equal(game$player$health, 5)
  game$move("south")
  expect_equal(game$player$health, 6)
})

test_that("a worn ring that leaves the pack is taken off", {
  player <- Player$new()
  player$items <- RING_NAME
  player$wear(RING_NAME)
  player$remove_item(RING_NAME)
  expect_false(player$is_wearing(RING_NAME))
  expect_error(player$wear(RING_NAME), "not carrying")
})

test_that("putting the ring on or off in a fight costs the turn", {
  local_ui(menu = c(2L, 1L, 3L))
  # enemy misses after the ring goes on, then the flee succeeds
  local_rng(c(FALSE, TRUE))
  player <- Player$new()
  player$items <- RING_NAME

  Combat$new(player, make_enemy(health = 5))$run()

  expect_true(player$is_wearing(RING_NAME))
  expect_equal(player$items, RING_NAME)
})

test_that("the worn ring and step count survive saving and loading", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- local_game(ring_game())
  game$player$wear(RING_NAME)
  game$move("north")

  path <- save_game("ring", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  player <- get_game()$player
  expect_true(player$is_wearing(RING_NAME))
  expect_equal(player$ring_steps, 1L)
})

test_that("player saves from before the ring existed still load", {
  old <- Player$new()$to_list()
  old$worn <- NULL
  old$ring_steps <- NULL

  player <- Player$new()$restore(old)

  expect_equal(player$worn, character())
  expect_equal(player$ring_steps, 0L)
})
