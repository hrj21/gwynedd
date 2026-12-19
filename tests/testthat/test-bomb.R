bomb_game <- function() Game$new(world = make_world())

shop_of <- function(game) game$quests[["The trader"]]

n_bombs <- function(player) sum(player$items == "Hiraeth bomb")

# ---- the item -----------------------------------------------------------------

test_that("the player starts with two Hiraeth bombs", {
  expect_equal(n_bombs(Player$new()), 2L)
})

test_that("the bomb is a battle-only item with a short summary of its effect", {
  bomb <- get_item("Hiraeth bomb")
  expect_true(bomb$usable)
  expect_true(bomb$battle_only)
  expect_equal(bomb$hint, "3 damage, -3 armour")
  expect_equal(HIRAETH_BOMB_DAMAGE, 3)
  expect_equal(HIRAETH_BOMB_ARMOUR_LOSS, 3)
})

test_that("outside a fight the bomb is not offered and cannot be used", {
  log <- local_ui(menu = 0L)
  player <- Player$new()
  expect_false("Hiraeth bomb" %in% usable_items(player))
  expect_true("Hiraeth bomb" %in% usable_items(player, in_battle = TRUE))

  use_item_menu(player)
  expect_false(any(grepl("Hiraeth", log$menus[[1L]])))

  result <- get_item("Hiraeth bomb")$use(player)
  expect_false(result$consumed)
  expect_match(result$message, "only be used in battle")
  expect_equal(n_bombs(player), 2L)
})

test_that("in a fight the menu offers the bomb and says what it does", {
  log <- local_ui(menu = 0L)
  use_item_menu(Player$new(), enemy = make_enemy())
  expect_true("Hiraeth bomb (x2) - 3 damage, -3 armour" %in% log$menus[[1L]])
})

test_that("inventory() shows the bomb's effect", {
  log <- local_ui()
  local_game(bomb_game())
  inventory()
  expect_match(paste(log$said, collapse = "\n"), "Hiraeth bomb (x2) - 3 damage, -3 armour", fixed = TRUE)
})

# ---- using it ---------------------------------------------------------------------

test_that("the bomb does exactly 3 damage whatever the enemy's armour or level", {
  for (armour in c(0, 4, 10)) {
    for (level in c(1L, 9L, 30L)) {
      enemy <- make_enemy(health = 9, armour = armour)
      enemy$level <- level
      player <- Player$new()
      player$level <- 7L
      local_ui(menu = c(2L, 1L)) # the bomb is the second usable item
      use_item_menu(player, enemy = enemy)
      expect_equal(enemy$health, 6, info = paste("armour", armour, "level", level))
    }
  }
})

test_that("using a bomb consumes it", {
  local_ui(menu = 2L)
  player <- Player$new()
  use_item_menu(player, enemy = make_enemy(health = 9))
  expect_equal(n_bombs(player), 1L)
})

test_that("a bomb thrown in a fight lets the enemy respond", {
  local_ui(menu = c(2L, 2L, 3L)) # item menu, the bomb, then flee
  # enemy misses after the bomb; then the flee succeeds
  local_rng(c(FALSE, TRUE))
  player <- Player$new()
  enemy <- make_enemy(health = 10, strength = 2)

  Combat$new(player, enemy)$run()

  expect_equal(enemy$health, 7)
  expect_equal(n_bombs(player), 1L)
})

test_that("a bomb that kills the enemy wins the fight with no counter-attack", {
  log <- local_ui(menu = c(2L, 2L)) # item menu, then the bomb
  local_rng(logical()) # any dice roll (an enemy attack) would error
  player <- Player$new()
  enemy <- make_enemy(health = 3, armour = 10)

  outcome <- Combat$new(player, enemy)$run()

  expect_equal(outcome, "victory")
  expect_equal(player$health, player$max_health)
  expect_equal(player$kills, 1L)
  expect_match(paste(log$said, collapse = "\n"), "Test Beast dies")
})

test_that("two bombs can finish off a tough enemy", {
  local_ui(menu = c(2L, 2L, 2L, 2L))
  local_rng(c(FALSE)) # the enemy misses once, after the first bomb
  player <- Player$new()
  enemy <- make_enemy(health = 6, armour = 10)

  outcome <- Combat$new(player, enemy)$run()

  expect_equal(outcome, "victory")
  expect_equal(n_bombs(player), 0L)
})

test_that("the bomb text is concise", {
  log <- local_ui(menu = 2L)
  use_item_menu(Player$new(), enemy = make_enemy(health = 9))
  expect_true(any(grepl("^You hurl a Hiraeth bomb\\. Test Beast takes 3 damage\\.$", log$said)))
})

test_that("with no bombs left the battle menu offers only the other items", {
  log <- local_ui(menu = 0L)
  player <- Player$new()
  player$items <- player$items[player$items != "Hiraeth bomb"]
  use_item_menu(player, enemy = make_enemy())
  expect_false(any(grepl("Hiraeth", log$menus[[1L]])))
})

# ---- buying them -------------------------------------------------------------------------

test_that("the trader sells bombs at the bomb price each", {
  log <- local_ui(menu = c(2L, 2L, 0L))
  game <- bomb_game()
  game$player$gold <- 2 * BOMB_PRICE + 6

  game$visit_poi("Trader")

  expect_equal(n_bombs(game$player), 4L)
  expect_equal(game$player$gold, 6)
  expect_match(paste(log$said, collapse = "\n"), paste0("buy a hiraeth bomb for ", BOMB_PRICE, " gold"))
})

test_that("at most ten bombs can be bought, then the offer disappears", {
  log <- local_ui(menu = c(rep(2L, 10L), 0L, 0L))
  game <- bomb_game()
  game$player$gold <- 12 * BOMB_PRICE

  game$visit_poi("Trader")

  expect_equal(n_bombs(game$player), 2L + 10L)
  expect_equal(game$player$gold, 2 * BOMB_PRICE)
  expect_equal(shop_of(game)$bombs_sold, 10L)
  expect_false(any(grepl("Hiraeth", log$menus[[11L]])))

  game$visit_poi("Trader")
  expect_false(any(grepl("Hiraeth", log$menus[[12L]])))
})

test_that("the offer counts down the stock", {
  log <- local_ui(menu = c(2L, 2L, 0L))
  game <- bomb_game()
  game$player$gold <- 5 * BOMB_PRICE
  game$visit_poi("Trader")
  for (i in 1:3) {
    expected <- paste0("Hiraeth bomb (", BOMB_PRICE, " gold, ", BOMB_STOCK - i + 1L, " left")
    expect_true(any(grepl(expected, log$menus[[i]], fixed = TRUE)), info = i)
  }
})

test_that("bombs can't be bought without the gold", {
  local_ui(menu = c(2L, 0L))
  game <- bomb_game()
  game$player$gold <- BOMB_PRICE - 1
  game$visit_poi("Trader")
  expect_equal(n_bombs(game$player), 2L)
  expect_equal(game$player$gold, BOMB_PRICE - 1)
})

test_that("bombs bought count as gold spent", {
  local_ui(menu = c(2L, 0L))
  game <- bomb_game()
  game$player$gold <- 2 * BOMB_PRICE
  game$visit_poi("Trader")
  expect_equal(game$player$gold_spent, BOMB_PRICE)
})

test_that("bombs sold survive saving and loading", {
  local_ui(menu = c(2L, 2L, 2L, 0L))
  game <- local_game(bomb_game())
  game$player$gold <- 5 * BOMB_PRICE
  game$visit_poi("Trader")

  path <- save_game("bombs", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  expect_equal(shop_of(get_game())$bombs_sold, 3L)
  expect_equal(n_bombs(get_game()$player), 5L)
})

test_that("saves from before the bomb existed still load, with the stock untouched", {
  game <- bomb_game()
  saved <- game$to_list()
  saved$quests[["The trader"]]$bombs_sold <- NULL
  restored <- restore_game(saved)
  expect_equal(shop_of(restored)$bombs_sold, 0L)
})

# ---- it strips armour too -----------------------------------------------------------

throw_bomb <- function(enemy, player = Player$new()) {
  local_ui(menu = 2L, env = parent.frame())
  use_item_menu(player, enemy = enemy)
}

test_that("a bomb takes 3 armour off the enemy as well as doing damage", {
  enemy <- make_enemy(health = 9, armour = 5)
  throw_bomb(enemy)
  expect_equal(enemy$health, 6)
  expect_equal(enemy$armour, 2)
})

test_that("armour never goes below zero", {
  low <- make_enemy(health = 9, armour = 2)
  throw_bomb(low)
  expect_equal(low$armour, 0)

  none <- make_enemy(health = 9, armour = 0)
  throw_bomb(none)
  expect_equal(none$armour, 0)

  exact <- make_enemy(health = 9, armour = 3)
  throw_bomb(exact)
  expect_equal(exact$armour, 0)
})

test_that("the stripped armour is gone for the rest of the fight", {
  enemy <- make_enemy(health = 10, armour = 3)
  player <- Player$new()
  expect_equal(attack_odds(player, enemy)$power$power, 1:6) # power is unaffected by armour
  throw_bomb(enemy, player)

  local_ui(menu = c(1L, 3L)) # attack, then flee
  local_rng(c(TRUE, FALSE, TRUE)) # hit, enemy misses, flee works
  Combat$new(player, enemy)$run()

  # the lowest roll is power 1, and there is no armour left to reduce it
  expect_equal(enemy$health, 10 - HIRAETH_BOMB_DAMAGE - 1)
})

test_that("the message says how much armour was lost, and says nothing when there was none", {
  log <- local_ui(menu = 2L)
  use_item_menu(Player$new(), enemy = make_enemy(health = 9, armour = 5))
  expect_true(any(grepl("takes 3 damage and loses 3 armour\\.$", log$said)))

  log <- local_ui(menu = 2L)
  use_item_menu(Player$new(), enemy = make_enemy(health = 9, armour = 2))
  expect_true(any(grepl("takes 3 damage and loses 2 armour\\.$", log$said)))

  log <- local_ui(menu = 2L)
  use_item_menu(Player$new(), enemy = make_enemy(health = 9, armour = 0))
  expect_true(any(grepl("takes 3 damage\\.$", log$said)))
})

test_that("the damage still ignores armour however much there is", {
  enemy <- make_enemy(health = 9, armour = 10)
  throw_bomb(enemy)
  expect_equal(enemy$health, 6)
  expect_equal(enemy$armour, 7)
})

test_that("lose_armour reports what it removed", {
  enemy <- make_enemy(armour = 2)
  expect_equal(enemy$lose_armour(5), 2)
  expect_equal(enemy$armour, 0)
  expect_equal(enemy$lose_armour(5), 0)
})

test_that("the trader's bomb offer describes the armour loss", {
  log <- local_ui(menu = 0L)
  Game$new(world = make_world())$visit_poi("Trader")
  offer <- log$menus[[1L]][grepl("Hiraeth", log$menus[[1L]])]
  expect_match(offer, paste0("-", HIRAETH_BOMB_ARMOUR_LOSS, " armour in battle"), fixed = TRUE)
})

test_that("the war council's reward for the ledger is a crate of bombs", {
  log <- local_ui()
  game <- Game$new(world = make_world())
  before <- sum(game$player$items == "Hiraeth bomb")

  game$visit_poi("Tomen y Mur")
  game$visit_poi("Caernarfon City")

  expect_equal(sum(game$player$items == "Hiraeth bomb"), before + LEDGER_REWARD_BOMBS)
  expect_false(CRACHACH_RING_NAME %in% game$player$items)
  expect_equal(game$quests[["The quartermaster's ledger"]]$status, "Complete")
  said <- paste(log$said, collapse = "\n")
  expect_match(said, paste0("Hiraeth bomb (x", LEDGER_REWARD_BOMBS, ") added to your pack"), fixed = TRUE)
  expect_match(said, "Hiraeth\\s+bombs")
})
