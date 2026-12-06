test_that("hit_chance is bounded by its floor and by certainty", {
  expect_equal(hit_chance(dexterity = 1, agility = 5, floor = 0.6), 0.6)
  expect_equal(hit_chance(dexterity = 10, agility = 5, floor = 0.6), 1)
  expect_equal(hit_chance(dexterity = 1, agility = 1, floor = 0.5), 0.9)
})

test_that("flee_chance rewards agility and stays within bounds", {
  expect_gt(flee_chance(8, 2), flee_chance(2, 2))
  expect_equal(flee_chance(1, 10), 0.25)
  expect_equal(flee_chance(10, 1), 0.95)
})

test_that("killing the enemy wins the fight and awards experience", {
  log <- local_ui(menu = 1L)
  local_rng(TRUE)
  player <- Player$new()

  outcome <- Combat$new(player, make_enemy(health = 1))$run()

  expect_equal(outcome, "victory")
  expect_equal(player$experience, 10)
  expect_match(paste(log$said, collapse = "\n"), "is dead")
})

test_that("enemy armour reduces damage", {
  local_ui(menu = c(1L, 3L))
  # player hits, enemy misses, then player flees
  local_rng(c(TRUE, FALSE, TRUE))
  enemy <- make_enemy(health = 3, armour = 2)

  Combat$new(Player$new(), enemy)$run()

  expect_equal(enemy$health, 3)
})

test_that("the enemy takes its turn after the player uses an item", {
  local_ui(menu = c(2L, 1L, 3L))
  # enemy hits after the item, then the flee attempt succeeds
  local_rng(c(TRUE, TRUE))
  player <- Player$new()
  player$health <- 5

  Combat$new(player, make_enemy(strength = 1))$run()

  # 5 + 5 healed -> 10, -1 from the enemy's attack, -1 for fleeing penniless
  expect_equal(player$health, 8)
  expect_equal(sum(player$items == "Healing cawl"), 2L)
})

test_that("cancelling the item menu does not cost a turn", {
  local_ui(menu = c(2L, 0L, 3L))
  local_rng(TRUE)
  player <- Player$new()

  Combat$new(player, make_enemy())$run()

  expect_equal(sum(player$items == "Healing cawl"), 3L)
  # only the flee penalty was taken
  expect_equal(player$health, 9)
})

test_that("a failed escape lets the enemy attack and the fight continues", {
  local_ui(menu = c(3L, 1L))
  # flee fails, enemy misses, player hits and kills
  local_rng(c(FALSE, FALSE, TRUE))
  player <- Player$new()

  outcome <- Combat$new(player, make_enemy(health = 1))$run()

  expect_equal(outcome, "victory")
  expect_equal(player$health, 10)
})

test_that("a menu answer of 0 just re-prompts", {
  local_ui(menu = c(0L, 3L))
  local_rng(TRUE)
  updates <- 0L

  outcome <- Combat$new(Player$new(), make_enemy(), on_update = function() updates <<- updates + 1L)$run()

  expect_equal(outcome, "fled")
  expect_equal(updates, 0L)
})

test_that("fleeing costs a tenth of your gold, with a minimum of 5", {
  local_ui(menu = 3L)
  local_rng(TRUE)
  rich <- Player$new()
  rich$gold <- 100
  Combat$new(rich, make_enemy())$run()
  expect_equal(rich$gold, 90)

  local_ui(menu = 3L)
  local_rng(TRUE)
  poor <- Player$new()
  poor$gold <- 3
  Combat$new(poor, make_enemy())$run()
  expect_equal(poor$gold, 0)
  expect_equal(poor$health, 10)
})

test_that("the player dies if the enemy lands a killing blow", {
  log <- local_ui(menu = 1L)
  # player hits (but does not kill), enemy hits
  local_rng(c(TRUE, TRUE))
  player <- Player$new()
  player$health <- 1

  outcome <- Combat$new(player, make_enemy(health = 10))$run()

  expect_equal(outcome, "died")
  expect_false(player$is_alive())
  expect_match(paste(log$said, collapse = "\n"), "GAME OVER")
})

test_that("the player can die while fleeing with no gold", {
  local_ui(menu = 3L)
  local_rng(TRUE)
  player <- Player$new()
  player$health <- 1

  expect_equal(Combat$new(player, make_enemy(strength = 3))$run(), "died")
})
