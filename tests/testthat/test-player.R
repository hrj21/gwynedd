test_that("level_for_xp follows the XP table", {
  expect_equal(level_for_xp(0), 1L)
  expect_equal(level_for_xp(XP_TABLE$total_xp[[2L]]), 2L)
  expect_equal(level_for_xp(XP_TABLE$total_xp[[2L]] - 1), 1L)
})

test_that("gain_xp awards level-ups for each level gained", {
  player <- Player$new()
  expect_equal(player$gain_xp(1), 0L)
  expect_equal(player$level_ups, 0L)

  expect_equal(player$gain_xp(XP_TABLE$total_xp[[4L]]), 3L)
  expect_equal(player$level, 4L)
  expect_equal(player$level_ups, 3L)
})

test_that("improve spends a level-up and raises the trait", {
  player <- Player$new()
  expect_false(player$improve("Luck"))

  player$level_ups <- 2L
  expect_true(player$improve("Luck"))
  expect_equal(player$luck, 2L)
  expect_equal(player$level_ups, 1L)
})

test_that("improving Strength also raises maximum health", {
  player <- Player$new()
  player$level_ups <- 1L
  player$improve("Strength")
  expect_equal(player$max_health, 11)
})

test_that("traits cannot exceed the maximum", {
  player <- Player$new()
  player$level_ups <- 1L
  player$agility <- TRAIT_MAX
  expect_false(player$improve("Agility"))
  expect_equal(player$level_ups, 1L)
})

test_that("heal is capped at max health and reports the amount healed", {
  player <- Player$new()
  player$health <- 7
  expect_equal(player$heal(5), 3)
  expect_equal(player$health, 10)
  expect_equal(player$heal(5), 0)
})

test_that("health and gold never go negative", {
  player <- Player$new()
  player$take_damage(100)
  expect_equal(player$health, 0)
  expect_false(player$is_alive())

  player$gold <- 3
  expect_equal(player$lose_gold(10), 3)
  expect_equal(player$gold, 0)
})

test_that("remove_item removes a single copy", {
  player <- Player$new()
  player$remove_item("Healing cawl")
  expect_equal(sum(player$items == "Healing cawl"), START_CAWLS - 1L)
  expect_error(player$remove_item("Dragon egg"), "No item")
})

test_that("ambush probability falls as luck rises", {
  player <- Player$new()
  before <- player$ambush_probability()
  player$luck <- 10L
  expect_lt(player$ambush_probability(), before)
})

test_that("player state survives a to_list()/restore() round trip", {
  player <- Player$new()
  player$gold <- 42
  player$items <- c("Rusty sword")
  copy <- Player$new()$restore(player$to_list())
  expect_equal(copy$to_list(), player$to_list())
})

test_that("restore rejects incomplete data", {
  expect_error(Player$new()$restore(list(level = 1)), "missing player field")
})

test_that("every trait has a level-up description", {
  expect_setequal(names(TRAIT_DESCRIPTIONS), TRAITS)
})
