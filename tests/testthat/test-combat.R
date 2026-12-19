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
  expect_gt(player$experience, 0) # how much depends on the enemy's level and the XP rate
  expect_match(paste(log$said, collapse = "\n"), "Test Beast dies")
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

  # 5 + 5 healed -> 10, then -1 from the enemy's attack; fleeing costs no health
  expect_equal(player$health, 9)
  expect_equal(sum(player$items == "Healing cawl"), START_CAWLS - 1L)
})

test_that("cancelling the item menu does not cost a turn", {
  local_ui(menu = c(2L, 0L, 3L))
  local_rng(TRUE)
  player <- Player$new()

  Combat$new(player, make_enemy())$run()

  expect_equal(sum(player$items == "Healing cawl"), START_CAWLS)
  # fleeing cost no health
  expect_equal(player$health, 10)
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

test_that("a successful escape never costs health, even with no gold", {
  log <- local_ui(menu = 3L)
  local_rng(TRUE)
  player <- Player$new()
  player$health <- 1
  player$gold <- 0

  outcome <- Combat$new(player, make_enemy(strength = 9))$run()

  expect_equal(outcome, "fled")
  expect_equal(player$health, 1)
  expect_true(player$is_alive())
  expect_true(any(grepl("^You escape\\.$", log$said)))
})

test_that("a successful escape never costs health when carrying gold either", {
  local_ui(menu = 3L)
  local_rng(TRUE)
  player <- Player$new()
  player$gold <- 40

  Combat$new(player, make_enemy(strength = 9))$run()

  expect_equal(player$health, player$max_health)
  expect_equal(player$gold, 35) # a tenth, with a minimum of 5
})

# ---- fleeing: a failed attempt guarantees the next one ------------------------

test_that("fleeing always works on the second attempt after a failure", {
  local_ui(menu = c(3L, 3L))
  # the first flee fails, the enemy misses, and the second flee needs no roll at all
  local_rng(c(FALSE, FALSE))
  player <- Player$new()

  outcome <- Combat$new(player, make_enemy())$run()

  expect_equal(outcome, "fled")
})

test_that("the guaranteed escape is not used up by a successful first attempt", {
  local_ui(menu = 3L)
  local_rng(TRUE)
  expect_equal(Combat$new(Player$new(), make_enemy())$run(), "fled")
})

test_that("the guarantee holds even if other actions happen in between", {
  local_ui(menu = c(3L, 1L, 3L))
  # flee fails, enemy misses, player hits (enemy survives), enemy misses, then flee
  local_rng(c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(Combat$new(Player$new(), make_enemy(health = 10))$run(), "fled")
})

test_that("each new fight gets a fresh chance of failing to flee", {
  local_ui(menu = c(3L, 3L))
  local_rng(c(FALSE, FALSE))
  Combat$new(Player$new(), make_enemy())$run() # fails once, then escapes

  # a brand new fight: the first flee attempt is rolled again
  local_ui(menu = 3L)
  local_rng(FALSE)
  combat <- Combat$new(Player$new(), make_enemy(health = 10))
  expect_error(combat$run(), "called more often than expected") # failed flee, then needs another menu
})

# ---- the menu shows the odds -------------------------------------------------------

test_that("the attack option shows the chance to hit and the range of attack power", {
  log <- local_ui(menu = 3L)
  local_rng(TRUE)
  player <- Player$new() # strength 1: power 1-6
  enemy <- make_enemy(armour = 1)

  Combat$new(player, enemy)$run()

  attack <- log$menus[[1L]][[1L]]
  expect_match(attack, "^Attack \\(\\d+% to hit, power 1-6 ")
  expect_match(attack, "\u2587|\u2588")
  expect_false(grepl("damage", attack))
})

test_that("the flee option shows the chance to escape, and 'certain' after a failure", {
  log <- local_ui(menu = c(3L, 3L))
  local_rng(c(FALSE, FALSE))
  player <- Player$new()
  enemy <- make_enemy()

  Combat$new(player, enemy)$run()

  expected <- round(100 * flee_chance(player$agility, enemy$agility))
  expect_equal(log$menus[[1L]][[3L]], paste0("Flee (", expected, "% to escape)"))
  expect_match(log$menus[[2L]][[3L]], "certain")
})

test_that("the odds shown agree with the model", {
  player <- Player$new()
  enemy <- make_enemy(armour = 0, agility = 4)
  odds <- attack_odds(player, enemy)

  expect_equal(odds$hit, hit_chance(player$dexterity, 4, floor = 0.6))
  expect_equal(sum(odds$power$prob), 1)
  expect_equal(odds$power$power, 1:6) # strength 1 + 0..5
})

test_that("the power shown does not depend on the enemy's armour, which is shown beside it", {
  player <- Player$new()
  expect_equal(attack_odds(player, make_enemy(armour = 3))$power$power, 1:6)
  expect_equal(attack_odds(player, make_enemy(armour = 10))$power$power, 1:6)

  expect_match(attack_label(player, make_enemy(armour = 3)), "power 1-6 .*, enemy armour 3\\)$")
  expect_false(grepl("armour", attack_label(player, make_enemy(armour = 0))))
})

test_that("weapons and strength raise the power shown", {
  player <- Player$new()
  player$strength <- 4L
  player$items <- "Steel sword"
  odds <- attack_odds(player, make_enemy(armour = 0))
  expect_equal(range(odds$power$power), c(4 + STEEL_SWORD_BONUS, 9 + STEEL_SWORD_BONUS))
  expect_match(attack_label(player, make_enemy()), paste0("power ", 4 + STEEL_SWORD_BONUS, "-", 9 + STEEL_SWORD_BONUS, " "))
})

test_that("the histogram follows the chance of each attack power", {
  player <- Player$new()
  odds <- attack_odds(player, make_enemy())
  expect_equal(odds$power$prob, ATTACK_WEIGHTS)
  expect_match(attack_label(player, make_enemy()), mini_histogram(ATTACK_WEIGHTS), fixed = TRUE)
})

test_that("the status line shows the enemy's armour once it has some", {
  log <- local_ui(menu = c(1L, 3L))
  local_rng(c(TRUE, FALSE, TRUE))
  Combat$new(Player$new(), make_enemy(health = 10, armour = 2))$run()
  # power 1 cannot get through 2 armour, so the enemy is unhurt
  expect_true(any(grepl("Test Beast 10 HP, 2 armour", log$said, fixed = TRUE)))

  log <- local_ui(menu = c(1L, 3L))
  local_rng(c(TRUE, FALSE, TRUE))
  Combat$new(Player$new(), make_enemy(health = 10, armour = 0))$run()
  expect_true(any(grepl("Test Beast 9 HP$", log$said)))
})

test_that("the mini histogram is tallest at the most likely damage", {
  bars <- strsplit(mini_histogram(ATTACK_WEIGHTS), "")[[1L]]
  expect_length(bars, 6L)
  expect_equal(bars[[1L]], "\u2588")
  expect_equal(bars[[6L]], "\u2581")
  expect_true(all(diff(match(bars, c("\u2581", "\u2582", "\u2583", "\u2584", "\u2585", "\u2586", "\u2587", "\u2588"))) <= 0))
})

# ---- the text is concise -------------------------------------------------------------

test_that("a round of fighting takes only a few lines", {
  log <- local_ui(menu = c(1L, 3L))
  # round 1: you hit (not killing), the enemy hits; then you flee
  local_rng(c(TRUE, TRUE, TRUE))
  player <- Player$new()
  enemy <- make_enemy(health = 10, strength = 2)

  Combat$new(player, enemy)$run()

  # opening, then: your attack, their attack, status line, and the flee message
  expect_lte(length(log$said), 6L)
  expect_true(all(lengths(strsplit(log$said[-1L], "\n")) <= 2L))
  expect_true(any(grepl("You hit for 1 \\(power 1 - 0 armour\\)\\.", log$said)))
  expect_true(any(grepl("Test Beast hits you for 2\\.", log$said)))
  expect_true(any(grepl("You 8/10 HP  \\|  Test Beast 9 HP", log$said)))
})

test_that("a miss and a kill are reported briefly", {
  log <- local_ui(menu = c(1L, 1L))
  local_rng(c(FALSE, FALSE, TRUE))
  Combat$new(Player$new(), make_enemy(health = 1))$run()

  expect_true(any(grepl("^You miss\\.$", log$said)))
  expect_true(any(grepl("Test Beast misses\\.", log$said)))
  expect_true(any(grepl("Test Beast dies\\. \\+\\d+ XP", log$said)))
})

# ---- levelling up is announced -------------------------------------------------------

test_that("winning a fight that levels the player up announces it", {
  log <- local_ui(menu = 1L)
  local_rng(TRUE)
  player <- Player$new()
  player$experience <- XP_TABLE$total_xp[[2L]] - 1 # one XP short of level 2

  Combat$new(player, make_enemy(health = 1))$run()

  said <- paste(log$said, collapse = "\n")
  expect_equal(player$level, 2L)
  expect_match(said, "LEVEL UP! You are now level 2")
  expect_match(said, "1 trait point to spend")
  expect_match(said, "level_up()", fixed = TRUE)
})

test_that("gaining several levels at once reports them", {
  log <- local_ui(menu = 1L)
  local_rng(TRUE)
  player <- Player$new()
  player$experience <- XP_TABLE$total_xp[[4L]] - 5

  Combat$new(player, make_enemy(health = 1))$run()

  expect_gte(player$level_ups, 1L)
  expect_match(paste(log$said, collapse = "\n"), "LEVEL UP! You are now level")
})

test_that("no level-up is announced when none was earned", {
  log <- local_ui(menu = 1L)
  local_rng(TRUE)
  Combat$new(Player$new(), make_enemy(health = 1))$run()
  expect_false(any(grepl("LEVEL UP", log$said)))
})

test_that("a level-up earned with a Hiraeth bomb is announced too", {
  log <- local_ui(menu = c(2L, 2L))
  local_rng(logical())
  player <- Player$new()
  player$experience <- XP_TABLE$total_xp[[2L]] - 1

  Combat$new(player, make_enemy(health = 3))$run()

  expect_match(paste(log$said, collapse = "\n"), "LEVEL UP!")
})

test_that("a level-up from walking into a fight is announced in the flow of the game", {
  log <- local_ui(menu = 1L)
  local_rng(c(TRUE, TRUE))
  game <- Game$new(world = make_world(matrix("Grass1", 5, 5), start = c(3L, 3L)))
  game$player$experience <- XP_TABLE$total_xp[[2L]] - 1
  testthat::local_mocked_bindings(spawn_enemy = function(group, player_level) make_enemy(health = 1))

  game$move("north")

  expect_match(paste(log$said, collapse = "\n"), "LEVEL UP!")
  expect_equal(game$player$level_ups, 1L)
})

test_that("the stats strip shows unspent level-ups beside the level", {
  player <- Player$new()
  expect_equal(level_text(player), "1")
  player$level <- 3L
  player$level_ups <- 2L
  expect_equal(level_text(player), "3 (+2)")
  player$level_ups <- 0L
  expect_equal(level_text(player), "3")
})
