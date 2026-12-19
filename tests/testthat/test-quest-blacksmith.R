smith_game <- function() Game$new(world = make_world())

smith_quest <- function(game) game$quests[["The blacksmith's commission"]]

test_that("the new points of interest exist on passable land", {
  world <- World$new()
  for (name in c("Copperopolis", "Talbot Port")) {
    tile <- world$tiles[which(world$tiles$poi == name), ]
    expect_equal(nrow(tile), 1L, info = name)
    expect_true(world$is_passable(tile$row, tile$col), info = name)
  }
  expect_equal(world$tiles[which(world$tiles$poi == "Talbot Port"), c("row", "col")],
               data.frame(row = 16L, col = 14L), ignore_attr = TRUE)

  caves <- read_table("pois.csv")
  copper <- caves[caves$name == "Copperopolis", ]
  expect_gt(copper$col, caves$col[caves$name == "Ogofau caves"])
  expect_lt(copper$col, caves$col[caves$name == "Grave of Gelert"])
})

test_that("ingots can be collected before the quest is started, once each", {
  log <- local_ui()
  game <- smith_game()
  quest <- smith_quest(game)

  game$visit_poi("Copperopolis")
  game$visit_poi("Talbot Port")
  expect_true("Copper ingot" %in% game$player$items)
  expect_true("Iron ingot" %in% game$player$items)
  expect_equal(quest$status, "Hidden")
  expect_false(quest$name %in% names(game$visible_quests()))

  game$visit_poi("Copperopolis")
  game$visit_poi("Talbot Port")
  expect_equal(sum(game$player$items == "Copper ingot"), 1L)
  expect_equal(sum(game$player$items == "Iron ingot"), 1L)
})

test_that("an ingot is not handed out again after it has been used", {
  local_ui()
  game <- smith_game()
  game$player$gold <- BRONZE_SWORD_COST
  game$visit_poi("Copperopolis")
  game$visit_poi("Blacksmith")
  expect_false("Copper ingot" %in% game$player$items)

  game$visit_poi("Copperopolis")
  expect_false("Copper ingot" %in% game$player$items)
})

test_that("the first visit to the blacksmith starts the quest", {
  local_ui()
  game <- smith_game()
  game$visit_poi("Blacksmith")

  quest <- smith_quest(game)
  expect_equal(quest$status, "Active")
  expect_equal(quest$stage, "copper")
  expect_true(quest$name %in% vapply(game$visible_quests(), function(q) q$name, ""))
})

test_that("without an ingot the blacksmith just repeats his request", {
  log <- local_ui()
  game <- smith_game()
  game$player$gold <- 1000
  game$visit_poi("Blacksmith")
  log$said <- character()

  game$visit_poi("Blacksmith")

  expect_match(paste(log$said, collapse = "\n"), "copper ingot from")
  expect_true("Rusty sword" %in% game$player$items)
  expect_equal(game$player$gold, 1000)
})

test_that("the sword is not forged without enough gold", {
  log <- local_ui()
  game <- smith_game()
  game$player$gold <- BRONZE_SWORD_COST - 1
  game$visit_poi("Copperopolis")
  game$visit_poi("Blacksmith")

  expect_true("Copper ingot" %in% game$player$items)
  expect_true("Rusty sword" %in% game$player$items)
  expect_false("Bronze sword" %in% game$player$items)
  expect_equal(game$player$gold, BRONZE_SWORD_COST - 1)
  expect_match(paste(log$said, collapse = "\n"), paste(BRONZE_SWORD_COST, "gold"))
})

test_that("forging the sword costs its price and replaces the rusty sword", {
  local_ui()
  game <- smith_game()
  game$player$gold <- BRONZE_SWORD_COST + 50
  game$visit_poi("Copperopolis")
  game$visit_poi("Blacksmith")

  player <- game$player
  expect_equal(player$gold, 50)
  expect_true("Bronze sword" %in% player$items)
  expect_false("Rusty sword" %in% player$items)
  expect_false("Copper ingot" %in% player$items)
  expect_equal(player$weapon_bonus(), BRONZE_SWORD_BONUS)
  expect_equal(smith_quest(game)$stage, "iron")
  expect_equal(smith_quest(game)$status, "Active")
})

test_that("the iron offer is made once the sword is forged", {
  log <- local_ui()
  game <- smith_game()
  game$player$gold <- BRONZE_SWORD_COST
  game$visit_poi("Copperopolis")
  game$visit_poi("Blacksmith")

  expect_match(paste(log$said, collapse = "\n"), "Talbot Port")
  expect_match(smith_quest(game)$description, "iron armour")
})

test_that("iron armour costs its price, raises armour and completes the quest", {
  local_ui()
  game <- smith_game()
  game$player$gold <- BRONZE_SWORD_COST
  game$visit_poi("Copperopolis")
  game$visit_poi("Blacksmith")
  game$visit_poi("Talbot Port")

  game$visit_poi("Blacksmith")
  expect_false("Iron armour" %in% game$player$items)
  expect_true("Iron ingot" %in% game$player$items)

  game$player$gold <- IRON_ARMOUR_COST + 10
  game$visit_poi("Blacksmith")
  player <- game$player
  expect_equal(player$gold, 10)
  expect_true("Iron armour" %in% player$items)
  expect_false("Iron ingot" %in% player$items)
  expect_equal(player$total_armour(), IRON_ARMOUR_BONUS)
  expect_equal(smith_quest(game)$status, "Complete")

  game$visit_poi("Blacksmith")
  expect_equal(player$gold, 10)
})

test_that("both ingots and enough gold finish the whole quest in one visit", {
  local_ui()
  game <- smith_game()
  game$visit_poi("Copperopolis")
  game$visit_poi("Talbot Port")
  game$player$gold <- BRONZE_SWORD_COST + IRON_ARMOUR_COST

  game$visit_poi("Blacksmith")

  expect_equal(smith_quest(game)$status, "Complete")
  expect_equal(game$player$gold, 0)
  expect_setequal(
    game$player$items,
    c("Bronze sword", "Iron armour", unique(Player$new()$items[Player$new()$items != "Rusty sword"]))
  )
})

test_that("the iron ingot is useless before the sword has been forged", {
  local_ui()
  game <- smith_game()
  game$player$gold <- 1000
  game$visit_poi("Talbot Port")
  game$visit_poi("Blacksmith")

  expect_true("Iron ingot" %in% game$player$items)
  expect_false("Iron armour" %in% game$player$items)
  expect_equal(smith_quest(game)$stage, "copper")
})

test_that("gear bonuses combine sensibly", {
  player <- Player$new()
  expect_equal(player$weapon_bonus(), 0)
  expect_equal(player$total_armour(), 0)

  player$items <- c("Rusty sword", "Bronze sword", "Iron armour")
  expect_equal(player$weapon_bonus(), BRONZE_SWORD_BONUS)
  player$armour <- 1
  expect_equal(player$total_armour(), 1 + IRON_ARMOUR_BONUS)
})

test_that("the bronze sword adds to the damage of an attack", {
  # attack hits, enemy misses, then the player flees successfully
  attack_once <- function(items) {
    local_ui(menu = c(1L, 3L))
    local_rng(c(TRUE, FALSE, TRUE))
    player <- Player$new()
    player$items <- items
    enemy <- make_enemy(health = 10)
    Combat$new(player, enemy)$run()
    enemy$health
  }

  # pick() is mocked to take the lowest roll, so unarmed damage is strength (1)
  expect_equal(attack_once("Rusty sword"), 9)
  expect_equal(attack_once("Bronze sword"), 10 - (1 + BRONZE_SWORD_BONUS))
})

test_that("iron armour reduces the damage the enemy deals", {
  local_ui(menu = c(1L, 3L))
  # player hits, enemy hits, then the player flees
  local_rng(c(TRUE, TRUE, TRUE))
  player <- Player$new()
  player$items <- "Iron armour"
  player$gold <- 100

  Combat$new(player, make_enemy(health = 10, strength = 3))$run()

  # 3 strength - 2 armour = 1 damage
  expect_equal(player$health, 9)
})

test_that("blacksmith quest state survives a save and load", {
  local_ui()
  game <- local_game(smith_game())
  game$player$gold <- BRONZE_SWORD_COST
  game$visit_poi("Copperopolis")
  game$visit_poi("Blacksmith")
  game$visit_poi("Talbot Port")

  path <- save_game("smith", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  quest <- smith_quest(get_game())
  expect_equal(quest$status, "Active")
  expect_equal(quest$stage, "iron")
  expect_true(quest$copper_found)
  expect_true(quest$iron_found)
  expect_match(quest$description, "iron armour")
  expect_true("Bronze sword" %in% get_game()$player$items)
})
