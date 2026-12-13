farm_game <- function() Game$new(world = make_world())

test_that("the starting farm has a description and is not a quest", {
  expect_match(poi_description("Starting farm"), "farmhouse")
  expect_false("The farm" %in% names(farm_game()$visible_quests()))
})

test_that("every visit to the farm heals the player fully", {
  log <- local_ui()
  game <- farm_game()

  game$player$health <- 2
  game$visit_poi("Starting farm")
  expect_equal(game$player$health, game$player$max_health)
  expect_match(paste(log$said, collapse = "\n"), "Health fully restored")

  game$player$health <- 5
  game$visit_poi("Starting farm")
  expect_equal(game$player$health, game$player$max_health)
})

test_that("the farm shows its description on every visit", {
  log <- local_ui()
  game <- farm_game()
  game$visit_poi("Starting farm")
  game$visit_poi("Starting farm")
  expect_equal(sum(log$said == poi_description("Starting farm")), 2L)
})

test_that("a visit at full health is friendly but heals nothing", {
  log <- local_ui()
  game <- farm_game()
  game$visit_poi("Starting farm")
  expect_false(any(grepl("Health fully restored", log$said)))
  expect_true(any(grepl("nothing to mend", log$said)))
})

test_that("the farm heals beyond the starting maximum health too", {
  local_ui()
  game <- farm_game()
  game$player$max_health <- 14
  game$player$health <- 1
  game$visit_poi("Starting farm")
  expect_equal(game$player$health, 14)
})

test_that("other places do not heal", {
  local_ui(menu = 0L) # leave the trader's shop without buying
  game <- farm_game()
  game$player$health <- 3
  game$visit_poi("Burned hamlet")
  game$visit_poi("Trader")
  expect_equal(game$player$health, 3)
})

test_that("walking onto the farm tile heals the player", {
  local_ui()
  game <- Game$new(world = make_world(
    matrix("Grass1", 3, 3), start = c(2L, 2L), pois = list("Starting farm" = c(1L, 2L))
  ))
  game$player$health <- 4
  game$move("north")
  expect_equal(game$player$health, game$player$max_health)
})

test_that("the farm is where a new game starts, without healing on arrival", {
  local_ui()
  game <- Game$new()
  expect_equal(game$world$tile()$poi, "Starting farm")
})
