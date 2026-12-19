two_rings <- function(game) {
  game$player$items <- c(game$player$items, RING_NAME, CRACHACH_RING_NAME)
  game
}

ring_world_game <- function(health = 5) {
  game <- Game$new(world = make_world(matrix("Grass1", 9, 9), start = c(5L, 5L)))
  game$player$health <- health
  game
}

# ---- the rule: one magic ring at a time -----------------------------------------

test_that("both rings share the ring slot, and ordinary items have none", {
  expect_equal(get_item(RING_NAME)$slot, "ring")
  expect_equal(get_item(CRACHACH_RING_NAME)$slot, "ring")
  expect_null(get_item("Steel sword")$slot)
})

test_that("wearing one ring takes off the other", {
  player <- two_rings(Game$new(world = make_world()))$player

  expect_equal(player$wear(RING_NAME), character())
  expect_equal(player$worn, RING_NAME)

  removed <- player$wear(CRACHACH_RING_NAME)
  expect_equal(removed, RING_NAME)
  expect_equal(player$worn, CRACHACH_RING_NAME)
  expect_false(player$is_wearing(RING_NAME))
})

test_that("two rings can never be worn together", {
  player <- two_rings(Game$new(world = make_world()))$player
  for (ring in c(RING_NAME, CRACHACH_RING_NAME, RING_NAME, CRACHACH_RING_NAME)) {
    player$wear(ring)
    expect_length(player$worn_in_slot("ring"), 1L)
  }
})

test_that("use_item swaps rings and says so", {
  log <- local_ui(menu = 3L)
  game <- two_rings(Game$new(world = make_world()))
  player <- game$player
  player$wear(RING_NAME)

  # the menu lists healing cawl, Iechyd da (worn), then the Crachach ring: choose the last
  expect_true(use_item_menu(player, game))

  expect_true(player$is_wearing(CRACHACH_RING_NAME))
  expect_false(player$is_wearing(RING_NAME))
  expect_match(paste(log$said, collapse = "\n"), "take off the Ring of Iechyd da")
})

test_that("taking a ring off leaves the other alone", {
  player <- two_rings(Game$new(world = make_world()))$player
  player$wear(CRACHACH_RING_NAME)
  player$unwear(RING_NAME) # not worn: no effect
  expect_true(player$is_wearing(CRACHACH_RING_NAME))
})

test_that("receiving a ring puts it on, and tells the player only one can be worn", {
  log <- local_ui()
  player <- Player$new()

  receive_ring(player, RING_NAME)

  expect_true(player$is_wearing(RING_NAME))
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "You put it on")
  expect_match(said, "Only one magic ring can be worn at once")
})

test_that("a second ring received stays in the pack while one is worn, with the notice", {
  log <- local_ui()
  player <- Player$new()
  receive_ring(player, RING_NAME)
  log$said <- character()

  receive_ring(player, CRACHACH_RING_NAME)

  expect_true(CRACHACH_RING_NAME %in% player$items)
  expect_true(player$is_wearing(RING_NAME))
  expect_false(player$is_wearing(CRACHACH_RING_NAME))
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "already wearing the Ring of Iechyd da")
  expect_match(said, "Only one magic ring can be worn at once")
})

# Play the Gelert quest through to its reward.
gelert_reward <- function(game) {
  game$visit_poi("Caernarfon City")
  game$visit_poi("Grave of Gelert")
  game$visit_poi("Caernarfon City")
}

test_that("both rings carry the notice when received through quests", {
  log <- local_ui()
  game <- Game$new(world = make_world())
  gelert_reward(game)
  expect_equal(sum(grepl("Only one magic ring can be worn at once", log$said)), 1L)

  game$quests[["Missing daughter"]]$status <- "Complete"
  game$visit_poi("Abandoned pitch")
  game$visit_poi("Burned hamlet")
  expect_equal(sum(grepl("Only one magic ring can be worn at once", log$said)), 2L)
})

test_that("receiving a ring says what it does when worn", {
  log <- local_ui()
  player <- Player$new()
  receive_ring(player, CRACHACH_RING_NAME)
  expect_match(
    paste(log$said, collapse = "\n"),
    paste0("When worn, it earns you ", CRACHACH_GOLD, " gold for every square you travel"), fixed = TRUE
  )

  log <- local_ui()
  receive_ring(Player$new(), RING_NAME)
  expect_match(
    paste(log$said, collapse = "\n"),
    paste0("When worn, it restores ", RING_HEAL, " health for every ", RING_STEPS, " squares you travel"),
    fixed = TRUE
  )
})

# ---- the Ring of the Crachach -------------------------------------------------------

test_that("the Crachach ring pays its gold per square while worn", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- ring_world_game()
  game$player$items <- c(game$player$items, CRACHACH_RING_NAME)
  game$player$wear(CRACHACH_RING_NAME)

  for (direction in c("north", "east", "south", "west", "northeast")) game$move(direction)

  expect_equal(game$player$gold, 5 * CRACHACH_GOLD)
  expect_equal(CRACHACH_GOLD, 5)
})

test_that("it pays nothing when not worn, or on blocked steps", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- ring_world_game()
  game$player$items <- c(game$player$items, CRACHACH_RING_NAME)

  game$move("north")
  expect_equal(game$player$gold, 0)

  game$player$wear(CRACHACH_RING_NAME)
  game$world$move_to(1L, 5L)
  game$move("north") # off the edge of the map
  expect_equal(game$player$gold, 0)
})

test_that("only the worn ring's effect applies when swapping", {
  local_ui()
  local_rng(rep(FALSE, 20))
  game <- two_rings(ring_world_game(health = 5))

  game$player$wear(CRACHACH_RING_NAME)
  game$move("north")
  game$move("north")
  expect_equal(game$player$gold, 2 * CRACHACH_GOLD)
  expect_equal(game$player$health, 5) # no healing from the other ring

  game$player$wear(RING_NAME)
  game$move("south")
  game$move("south")
  expect_equal(game$player$gold, 2 * CRACHACH_GOLD) # no more gold
  expect_equal(game$player$health, 6) # healing instead
})

test_that("the Gelert quest rewards the Crachach ring, put on at once, with what it does", {
  log <- local_ui()
  game <- Game$new(world = make_world())
  quest <- game$quests[["A bone for Gelert"]]

  gelert_reward(game)

  expect_equal(quest$status, "Complete")
  expect_true(CRACHACH_RING_NAME %in% game$player$items)
  expect_true(game$player$is_wearing(CRACHACH_RING_NAME))
  expect_equal(game$player$gold, HOUND_REWARD_GOLD) # the old rewards are kept
  expect_true("Weldfawr" %in% game$player$items)
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "crachach wear them at court")
  expect_match(said, "earns you 5 gold for every square you travel")
  expect_match(quest$description, "Ring of the Crachach")
})

test_that("the ledger quest no longer gives the ring", {
  local_ui()
  game <- Game$new(world = make_world())
  game$visit_poi("Tomen y Mur")
  game$visit_poi("Caernarfon City")
  expect_false(CRACHACH_RING_NAME %in% game$player$items)
})

test_that("the ring reward is kept in the pack if another ring is already worn", {
  local_ui()
  game <- Game$new(world = make_world())
  game$player$add_item(RING_NAME)
  game$player$wear(RING_NAME)

  gelert_reward(game)

  expect_true(CRACHACH_RING_NAME %in% game$player$items)
  expect_true(game$player$is_wearing(RING_NAME))
  expect_false(game$player$is_wearing(CRACHACH_RING_NAME))
})

test_that("a rygbi ring received while wearing the Crachach ring stays in the pack", {
  local_ui()
  game <- Game$new(world = make_world())
  game$quests[["Missing daughter"]]$status <- "Complete"
  game$player$add_item(CRACHACH_RING_NAME)
  game$player$wear(CRACHACH_RING_NAME)

  game$visit_poi("Abandoned pitch")
  game$visit_poi("Burned hamlet")

  expect_true(RING_NAME %in% game$player$items)
  expect_true(game$player$is_wearing(CRACHACH_RING_NAME))
  expect_false(game$player$is_wearing(RING_NAME))
})

test_that("the worn ring survives saving and loading", {
  local_ui()
  game <- local_game(two_rings(Game$new(world = make_world())))
  game$player$wear(CRACHACH_RING_NAME)
  path <- save_game("crachach", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)
  expect_equal(get_game()$player$worn, CRACHACH_RING_NAME)
})
