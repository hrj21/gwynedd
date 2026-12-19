test_that("scale_stat leaves level-1 stats unchanged and respects bounds", {
  expect_equal(scale_stat(5, level = 1), 5)
  expect_equal(scale_stat(0, level = 1, lower = 0L), 0)
  expect_equal(scale_stat(5, level = 5), 5 + floor(4 / ENEMY_GROWTH_LIMITER))
  expect_equal(scale_stat(8, level = 40), ENEMY_STAT_MAX)
  expect_equal(scale_stat(0, level = 1), 1)
})

test_that("enemy stats grow with level", {
  template <- list(
    name = "Beast", health = 4, armour = 0, dexterity = 2, strength = 2,
    agility = 2, description = "."
  )
  weak   <- Enemy$new(template, level = 1)
  strong <- Enemy$new(template, level = 9)
  expect_gt(strong$health, weak$health)
  expect_gt(strong$strength, weak$strength)
  expect_gt(strong$armour, weak$armour)
})

test_that("take_damage floors health at zero", {
  enemy <- make_enemy(health = 3)
  enemy$take_damage(10)
  expect_equal(enemy$health, 0)
  expect_true(enemy$is_dead())
})

test_that("spawn_enemy returns a level-appropriate enemy for each group", {
  set.seed(7312)
  for (group in c("Plain", "Grass", "Forest", "Ice", "Mud", "Building", "Bridge")) {
    enemy <- spawn_enemy(group, player_level = 5L)
    expect_s3_class(enemy, "Enemy")
    expect_gte(enemy$level, 3L)
    expect_lte(enemy$level, 7L)
  }
  expect_error(spawn_enemy("Water", 1L), "No enemies")
})

test_that("ambient_message returns NULL or a string from the right group", {
  set.seed(2840)
  messages <- replicate(50, ambient_message("Bridge"), simplify = FALSE)
  texts <- read_table("ambient.csv")$text[read_table("ambient.csv")$group == "Bridge"]
  for (m in messages) expect_true(is.null(m) || m %in% texts)
})
