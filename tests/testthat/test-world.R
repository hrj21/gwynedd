test_that("the shipped map loads with the expected shape", {
  world <- World$new()
  expect_equal(nrow(world$tiles), 900L)
  expect_equal(c(world$n_rows, world$n_cols), c(30L, 30L))
  expect_equal(world$pos, c(29L, 29L))
  expect_equal(world$tile()$poi, "Starting farm")
})

test_that("only the 3x3 block around the start is revealed initially", {
  world <- World$new()
  expect_equal(sum(world$tiles$seen), 9L)
  expect_true(all(world$tiles$seen[world$index(28:30, 28:30)]))
})

test_that("every terrain group can be fought on and has atmosphere", {
  terrain <- read_table("terrain.csv")
  groups <- setdiff(unique(terrain$group), "Water")
  encounters <- read_table("encounters.csv")
  ambient <- read_table("ambient.csv")
  enemies <- read_table("enemies.csv")

  expect_true(all(groups %in% encounters$group))
  expect_true(all(groups %in% ambient$group))
  expect_true(all(encounters$enemy %in% enemies$name))
})

test_that("points of interest are on land and unique", {
  world <- World$new()
  poi_tiles <- world$tiles[!is.na(world$tiles$poi), ]
  expect_equal(nrow(poi_tiles), nrow(read_table("pois.csv")))
  expect_false(any(poi_tiles$group == "Water"))
  expect_false(anyDuplicated(poi_tiles$poi) > 0L)
})

test_that("border_hits reports each edge that a step would cross", {
  world <- make_world(start = c(1L, 1L))
  expect_equal(world$border_hits(-1L, 0L), "north")
  expect_equal(world$border_hits(0L, -1L), "west")
  expect_setequal(world$border_hits(-1L, -1L), c("north", "west"))
  expect_equal(world$border_hits(1L, 1L), character())

  world$move_to(3L, 3L)
  expect_equal(world$border_hits(1L, 0L), "south")
  expect_equal(world$border_hits(0L, 1L), "east")
})

test_that("diagonal steps along an edge only report the edge being crossed", {
  world <- make_world(start = c(1L, 2L))
  expect_equal(world$border_hits(-1L, 1L), "north")
})

test_that("reveal is clipped at the map edge", {
  world <- make_world(matrix("Grass1", 5, 5), start = c(1L, 1L))
  expect_equal(sum(world$tiles$seen), 4L)
})

test_that("water is impassable", {
  types <- matrix("Grass1", 3, 3)
  types[1, 2] <- "Water"
  world <- make_world(types)
  expect_false(world$is_passable(1L, 2L))
  expect_true(world$is_passable(1L, 1L))
})

test_that("world state survives a to_list()/restore() round trip", {
  world <- make_world(matrix("Grass1", 5, 5), start = c(1L, 1L))
  world$move_to(4L, 4L)

  fresh <- make_world(matrix("Grass1", 5, 5), start = c(1L, 1L))
  fresh$restore(world$to_list())
  expect_equal(fresh$pos, world$pos)
  expect_equal(fresh$tiles$seen, world$tiles$seen)
})

test_that("every point of interest has a valid map symbol", {
  pois <- read_table("pois.csv")
  expect_true(all(pois$symbol %in% 21:25))
  expect_equal(sum(!is.na(World$new()$tiles$symbol)), nrow(pois))
})

test_that("map symbols for points of interest appear only once revealed, then stay", {
  world <- make_world(
    matrix("Grass1", 1, 6),
    start = c(1L, 1L),
    pois = list("Near" = c(1L, 2L), "Far" = c(1L, 6L))
  )
  # layer 2 is the points-of-interest layer, layer 3 the player
  poi_layer <- function() ggplot2::layer_data(plot_world(world), 2L)

  expect_equal(nrow(poi_layer()), 1L)
  expect_equal(poi_layer()$x, 2)

  world$move_to(1L, 5L)
  expect_setequal(poi_layer()$x, c(2, 6))

  world$move_to(1L, 1L)
  expect_setequal(poi_layer()$x, c(2, 6))
})
