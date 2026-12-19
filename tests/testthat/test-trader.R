trader_game <- function(gold = 0) {
  game <- Game$new(world = make_world())
  game$player$gold <- gold
  game
}

shop <- function(game) game$quests[["The trader"]]

# What the trader's menu says for the stock that never changes until sold.
cawl_offer     <- paste0("Healing cawl (", CAWL_PRICE, " gold, ", CAWL_STOCK, " left)")
bomb_offer     <- paste0(
  "Hiraeth bomb (", BOMB_PRICE, " gold, ", BOMB_STOCK, " left, ", HIRAETH_BOMB_DAMAGE,
  " damage, -", HIRAETH_BOMB_ARMOUR_LOSS, " armour in battle)"
)
weldfawr_offer <- paste0("Weldfawr (", WELDFAWR_PRICE, " gold, ", WELDFAWR_STOCK, " left)")

n_of <- function(game, item) sum(game$player$items == item)

test_that("the trader is at 15,2 and her shop is not in the quest log", {
  tile <- World$new()$tiles
  expect_equal(which(tile$poi == "Trader"), (15L - 1L) * 30L + 2L)
  expect_false("The trader" %in% names(trader_game()$visible_quests()))
})

test_that("she greets the player with 'Ah shwmae' on every visit", {
  log <- local_ui(menu = c(0L, 0L))
  game <- trader_game()

  game$visit_poi("Trader")
  game$visit_poi("Trader")

  expect_equal(sum(grepl("Ah shwmae", log$said)), 2L)
})

# the player has proved themselves with the blacksmith's bronze sword
with_bronze <- function(game) {
  game$player$items <- c(game$player$items[game$player$items != "Rusty sword"], "Bronze sword")
  game
}

test_that("the menu lists prices, stock and the sword's bonus", {
  log <- local_ui(menu = 0L)
  with_bronze(trader_game())$visit_poi("Trader")

  expect_equal(
    log$menus[[1L]],
    c(
      cawl_offer, bomb_offer, weldfawr_offer,
      paste0("Steel sword (", STEEL_SWORD_PRICE, " gold + your bronze sword, +", STEEL_SWORD_BONUS, " damage)")
    )
  )
})

test_that("steel is not for sale to someone with only the rusty sword", {
  log <- local_ui(menu = 0L)
  game <- trader_game(gold = 500)

  game$visit_poi("Trader")

  expect_equal(log$menus[[1L]], c(cawl_offer, bomb_offer, weldfawr_offer))
  expect_match(paste(log$said, collapse = "\n"), "bronze blade first")
  expect_false("Steel sword" %in% game$player$items)
})

test_that("the trader notices the bronze sword once, then offers steel", {
  log <- local_ui(menu = c(0L, 0L))
  game <- with_bronze(trader_game(gold = 500))

  game$visit_poi("Trader")
  game$visit_poi("Trader")

  expect_equal(sum(grepl("earned a look", log$said)), 1L)
  expect_false(any(grepl("bronze blade first", log$said)))
})

test_that("steel can't be reached by the gate being skipped: the order is rusty, bronze, steel", {
  local_ui(menu = c(0L, 0L, 4L, 0L))
  game <- trader_game(gold = 500)
  game$visit_poi("Trader") # rusty: no steel
  expect_false("Steel sword" %in% game$player$items)

  with_bronze(game)
  game$visit_poi("Trader") # bronze: steel offered, but we leave
  game$visit_poi("Trader") # buy it
  expect_true("Steel sword" %in% game$player$items)
  expect_equal(game$player$weapon_bonus(), STEEL_SWORD_BONUS)
})

test_that("any number of healing cawls can be bought at the cawl price each", {
  local_ui(menu = c(1L, 1L, 1L, 1L, 0L))
  game <- trader_game(gold = 4 * CAWL_PRICE + 5)

  game$visit_poi("Trader")

  expect_equal(game$player$gold, 5)
  expect_equal(n_of(game, "Healing cawl"), START_CAWLS + 4L)
})

test_that("purchases need enough gold", {
  log <- local_ui(menu = c(1L, 3L, 4L, 0L))
  game <- with_bronze(trader_game(gold = 2))

  game$visit_poi("Trader")

  expect_equal(game$player$gold, 2)
  expect_equal(n_of(game, "Healing cawl"), START_CAWLS)
  expect_equal(n_of(game, "Weldfawr"), 0L)
  expect_false("Steel sword" %in% game$player$items)
  expect_equal(sum(grepl("can't afford it", log$said)), 3L)
  expect_equal(log$redraws, 0L)
})

test_that("at most the stocked number of weldfawr are sold, at the weldfawr price each", {
  log <- local_ui(menu = c(rep(3L, WELDFAWR_STOCK), 0L, 0L))
  game <- trader_game(gold = (WELDFAWR_STOCK + 1) * WELDFAWR_PRICE)

  game$visit_poi("Trader")
  expect_equal(n_of(game, "Weldfawr"), WELDFAWR_STOCK)
  expect_equal(game$player$gold, WELDFAWR_PRICE)
  expect_equal(shop(game)$weldfawr_sold, WELDFAWR_STOCK)

  # the offer disappears for the rest of the shop's life
  expect_false(any(grepl("Weldfawr", log$menus[[WELDFAWR_STOCK + 1L]])))
  game$visit_poi("Trader")
  expect_false(any(grepl("Weldfawr", log$menus[[WELDFAWR_STOCK + 2L]])))
})

test_that("at most the stocked number of healing cawls are sold, then the offer disappears", {
  log <- local_ui(menu = c(rep(1L, CAWL_STOCK), 0L, 0L))
  game <- trader_game(gold = (CAWL_STOCK + 2) * CAWL_PRICE)

  game$visit_poi("Trader")

  expect_equal(n_of(game, "Healing cawl"), START_CAWLS + CAWL_STOCK)
  expect_equal(game$player$gold, 2 * CAWL_PRICE)
  expect_equal(shop(game)$cawls_sold, CAWL_STOCK)
  expect_equal(CAWL_STOCK, 15L)
  expect_false(any(grepl("Healing cawl", log$menus[[CAWL_STOCK + 1L]])))

  game$visit_poi("Trader") # still gone on the next visit
  expect_false(any(grepl("Healing cawl", log$menus[[CAWL_STOCK + 2L]])))
})

test_that("the cawl offer counts its stock down", {
  log <- local_ui(menu = c(1L, 1L, 0L))
  game <- trader_game(gold = 5 * CAWL_PRICE)
  game$visit_poi("Trader")
  for (i in 1:3) {
    expected <- paste0("Healing cawl (", CAWL_PRICE, " gold, ", CAWL_STOCK - i + 1L, " left)")
    expect_true(expected %in% log$menus[[i]], info = i)
  }
})

test_that("cawls sold survive saving and loading, and old saves start with none sold", {
  local_ui(menu = c(1L, 1L, 0L))
  game <- local_game(trader_game(gold = 5 * CAWL_PRICE))
  game$visit_poi("Trader")
  path <- save_game("cawls", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)
  expect_equal(shop(get_game())$cawls_sold, 2L)

  saved <- Game$new(world = make_world())$to_list()
  saved$quests[["The trader"]]$cawls_sold <- NULL
  expect_equal(shop(restore_game(saved))$cawls_sold, 0L)
})

test_that("the steel sword can be bought once, at the trade-in price", {
  log <- local_ui(menu = c(4L, 0L, 0L))
  game <- with_bronze(trader_game(gold = STEEL_SWORD_PRICE + 25))

  game$visit_poi("Trader")
  expect_true("Steel sword" %in% game$player$items)
  expect_equal(game$player$gold, 25)
  expect_equal(game$player$weapon_bonus(), STEEL_SWORD_BONUS)
  expect_false("Bronze sword" %in% game$player$items) # handed in as part payment

  expect_false(any(grepl("Steel", log$menus[[2L]])))
  game$visit_poi("Trader")
  expect_equal(n_of(game, "Steel sword"), 1L)
})

test_that("the steel sword is one step better than bronze, as bronze was over rusty", {
  expect_equal(STEEL_SWORD_BONUS - BRONZE_SWORD_BONUS, BRONZE_SWORD_BONUS - 0)
  player <- Player$new()
  player$items <- c("Rusty sword", "Bronze sword", "Steel sword")
  expect_equal(player$weapon_bonus(), STEEL_SWORD_BONUS)
})

test_that("the map is redrawn only after something was bought", {
  log <- local_ui(menu = c(1L, 0L, 0L))
  game <- trader_game(gold = CAWL_PRICE)

  game$visit_poi("Trader")
  expect_equal(log$redraws, 1L)

  game$visit_poi("Trader")
  expect_equal(log$redraws, 1L)
})

test_that("leaving without buying gets a friendly remark", {
  log <- local_ui(menu = 0L)
  trader_game(gold = 50)$visit_poi("Trader")
  expect_true(any(grepl("Looking is free", log$said)))
})

test_that("stock sold survives saving and loading", {
  local_ui(menu = c(3L, 4L, 0L))
  game <- local_game(with_bronze(trader_game(gold = WELDFAWR_PRICE + STEEL_SWORD_PRICE + 10)))
  game$visit_poi("Trader")

  path <- save_game("shop", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  restored <- shop(get_game())
  expect_equal(restored$weldfawr_sold, 1L)
  expect_true(restored$steel_sold)
  expect_true(restored$met)
})

test_that("the trader explains her usual price and the trade-in deal", {
  log <- local_ui(menu = c(0L, 0L))
  game <- with_bronze(trader_game(gold = 500))

  game$visit_poi("Trader")
  said <- paste(log$said, collapse = "\n")
  expect_match(said, paste0(STEEL_SWORD_FULL_PRICE, "\\s+gold, normally"))
  expect_match(said, "bronze sword")
  expect_match(said, paste0(STEEL_SWORD_PRICE, "\\s*gold"))

  game$visit_poi("Trader") # the reminder on later visits
  expect_match(paste(log$said, collapse = "\n"), paste0("normally\\s+", STEEL_SWORD_FULL_PRICE))
  expect_gt(STEEL_SWORD_FULL_PRICE, STEEL_SWORD_PRICE) # a genuine discount
})

test_that("the bronze sword is only handed over if the sale goes through", {
  local_ui(menu = c(4L, 0L))
  game <- with_bronze(trader_game(gold = STEEL_SWORD_PRICE - 1))

  game$visit_poi("Trader")

  expect_true("Bronze sword" %in% game$player$items)
  expect_false("Steel sword" %in% game$player$items)
  expect_equal(game$player$gold, STEEL_SWORD_PRICE - 1)
})

test_that("buying steel leaves exactly the right pack and bonus", {
  log <- local_ui(menu = c(4L, 0L))
  game <- with_bronze(trader_game(gold = STEEL_SWORD_PRICE + 5))

  game$visit_poi("Trader")

  expect_equal(game$player$gold, 5)
  expect_equal(n_of(game, "Steel sword"), 1L)
  expect_equal(n_of(game, "Bronze sword"), 0L)
  expect_equal(game$player$weapon_bonus(), STEEL_SWORD_BONUS)
  expect_match(paste(log$said, collapse = "\n"), "and your bronze sword")
})

# ---- a sold-out shop -----------------------------------------------------------------

sell_out <- function(game) {
  quest <- shop(game)
  quest$cawls_sold    <- CAWL_STOCK
  quest$bombs_sold    <- BOMB_STOCK
  quest$weldfawr_sold <- WELDFAWR_STOCK
  quest$steel_sold    <- TRUE
  game
}

test_that("a sold-out shop has no offers", {
  expect_length(shop(sell_out(trader_game()))$offers(Player$new()), 0L)
})

test_that("visiting a sold-out shop says so, without opening an empty menu", {
  log <- local_ui() # any call to the menu would fail
  game <- sell_out(trader_game(gold = 500))

  game$visit_poi("Trader")

  expect_length(log$menus, 0L)
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "Sold out")
  expect_false(grepl("Looking is free", said))
  expect_equal(log$redraws, 0L)
})

test_that("a sold-out shop is announced on every visit", {
  log <- local_ui()
  game <- sell_out(trader_game())
  game$visit_poi("Trader")
  game$visit_poi("Trader")
  expect_equal(sum(grepl("Sold out", log$said)), 2L)
  expect_length(log$menus, 0L)
})

test_that("buying the last item ends the visit with a cleared-out remark", {
  log <- local_ui(menu = 1L) # buy the one thing left
  game <- sell_out(trader_game(gold = 2 * CAWL_PRICE))
  stall <- shop(game)
  stall$cawls_sold <- CAWL_STOCK - 1L # one cawl left

  game$visit_poi("Trader")

  expect_equal(n_of(game, "Healing cawl"), START_CAWLS + 1L)
  expect_length(log$menus, 1L) # the menu is not shown again
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "cleared me out")
  expect_false(grepl("Go well|Come back in one piece", said)) # no second goodbye
  expect_equal(log$redraws, 1L)
})

test_that("only the steel sword left, and no bronze sword, says to come back with one", {
  log <- local_ui()
  game <- sell_out(trader_game())
  stall <- shop(game)
  stall$steel_sold <- FALSE

  game$visit_poi("Trader")

  expect_length(log$menus, 0L)
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "bronze blade first") # the usual reason she won't sell it
  expect_match(said, "Come back with a bronze sword")
  expect_false(grepl("Sold out, I'm afraid", said))
})

test_that("with a bronze sword the steel sword is still on offer in an otherwise empty shop", {
  log <- local_ui(menu = 0L)
  game <- with_bronze(sell_out(trader_game(gold = STEEL_SWORD_PRICE)))
  stall <- shop(game)
  stall$steel_sold <- FALSE

  game$visit_poi("Trader")

  expect_equal(length(log$menus), 1L)
  expect_equal(length(log$menus[[1L]]), 1L)
  expect_match(log$menus[[1L]], "Steel sword")
})

test_that("a shop with stock still behaves as before", {
  log <- local_ui(menu = 0L)
  trader_game(gold = 50)$visit_poi("Trader")
  expect_length(log$menus, 1L)
  expect_true(any(grepl("Looking is free", log$said)))
})
