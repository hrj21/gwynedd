test_that("commands fail helpfully when no game is in progress", {
  set_game(NULL)
  expect_error(n(), "No game in progress")
  expect_error(inventory(), "new_game")
})

test_that("moving updates position, reveals tiles and redraws the map once", {
  log <- local_ui()
  local_rng(FALSE) # no ambush
  game <- local_game(Game$new(world = make_world(matrix("Grass1", 5, 5), start = c(3L, 3L))))

  expect_true(n())
  expect_equal(game$world$pos, c(2L, 3L))
  expect_true(game$world$tiles$seen[game$world$index(1L, 4L)])
  expect_equal(log$redraws, 1L)
})

test_that("each compass helper moves in the matching direction", {
  local_ui()
  local_rng(rep(FALSE, 8))
  game <- local_game(Game$new(world = make_world(matrix("Grass1", 5, 5), start = c(3L, 3L))))

  expected <- list(
    n = c(2, 3), ne = c(2, 4), e = c(3, 4), se = c(4, 4),
    s = c(4, 3), sw = c(4, 2), w = c(3, 2), nw = c(2, 2)
  )
  for (cmd in names(expected)) {
    game$world$move_to(3L, 3L)
    get(cmd)()
    expect_equal(game$world$pos, as.integer(expected[[cmd]]), info = cmd)
  }
})

test_that("go() validates its direction", {
  local_game(Game$new(world = make_world()))
  expect_error(go("up"), "should be one of")
})

test_that("a diagonal step off the map is blocked with only the relevant message", {
  log <- local_ui()
  game <- local_game(Game$new(world = make_world(start = c(1L, 2L))))

  expect_false(ne())
  expect_equal(game$world$pos, c(1L, 2L))
  expect_equal(log$said, BORDER_MESSAGES$north)
  expect_equal(log$redraws, 0L)
})

test_that("a diagonal step out of a corner reports both borders", {
  log <- local_ui()
  game <- local_game(Game$new(world = make_world(start = c(1L, 3L))))

  expect_false(ne())
  expect_equal(game$world$pos, c(1L, 3L))
  expect_setequal(log$said, c(BORDER_MESSAGES$north, BORDER_MESSAGES$east))
})

test_that("water blocks movement", {
  types <- matrix("Grass1", 3, 3)
  types[2, 3] <- "Water"
  log <- local_ui()
  game <- local_game(Game$new(world = make_world(types, start = c(2L, 2L))))

  expect_false(e())
  expect_equal(game$world$pos, c(2L, 2L))
  expect_equal(log$said, WATER_MESSAGE)
})

test_that("an ambush starts a fight with an enemy for the terrain", {
  local_ui(menu = 3L)
  local_rng(c(TRUE, TRUE)) # ambushed, then flee succeeds
  game <- local_game(Game$new(world = make_world(matrix("Grass1", 5, 5), start = c(3L, 3L))))
  fought <- NULL
  testthat::local_mocked_bindings(
    spawn_enemy = function(group, player_level) {
      fought <<- group
      make_enemy()
    }
  )

  game$move("north")

  expect_equal(fought, "Grass")
  expect_equal(game$player$health, game$player$max_health) # fleeing costs no health
})

test_that("points of interest never trigger ambushes", {
  log <- local_ui()
  local_rng(logical()) # any call to chance() would error
  game <- local_game(Game$new(
    world = make_world(matrix("Grass1", 3, 3), start = c(2L, 2L), pois = list("Nowhere" = c(1L, 2L)))
  ))

  expect_true(n())
  expect_equal(log$said, character())
})

test_that("dying ends the game and further commands explain why", {
  log <- local_ui(menu = 1L)
  # ambushed; player hits without killing; enemy kills
  local_rng(c(TRUE, TRUE, TRUE))
  game <- local_game(Game$new(world = make_world(matrix("Grass1", 3, 3), start = c(2L, 2L))))
  game$player$health <- 1
  testthat::local_mocked_bindings(spawn_enemy = function(group, player_level) make_enemy(health = 10))

  game$move("north")

  expect_true(game$over)
  expect_equal(log$redraws, 0L)
  expect_error(n(), "adventure has ended")
})
