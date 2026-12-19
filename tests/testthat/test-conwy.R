conwy_game <- function() Game$new()

siege <- function(game) game$quests[["Storm Conwy Castle"]]

# The tile just west of Conwy Castle (7,19), where the player approaches from.
at_conwy_gate <- function(game) game$world$move_to(7L, 18L)

# A player strong enough to beat the champions and, with luck, the commander.
make_strong <- function(player) {
  player$strength <- 10L
  player$items <- c(player$items, "Steel sword")
  player$health <- player$max_health <- 100
  player
}

# Put the quest in the "champions defeated" state without playing the fights.
champions_beaten <- function(game) {
  quest <- siege(game)
  quest$status <- "Active"
  quest$shield_defeated <- TRUE
  quest$pike_defeated <- TRUE
  quest
}

# ---- the special enemies -------------------------------------------------------

test_that("a champion has doubled attributes, capped at 8", {
  # Soldier - Shield base stats: health 3, armour 3, dexterity 2, strength 1, agility 1
  shield <- champion_enemy("Soldier - Shield", level = 1L)
  expect_equal(shield$name, "Soldier - Shield")
  expect_equal(
    c(shield$health, shield$armour, shield$dexterity, shield$strength, shield$agility),
    c(6, 6, 4, 2, 2)
  )

  # Soldier - Pike base stats: health 4, armour 0, dexterity 4, strength 3, agility 2
  pike <- champion_enemy("Soldier - Pike", level = 1L)
  expect_equal(pike$name, "Soldier - Pike")
  expect_equal(
    c(pike$health, pike$armour, pike$dexterity, pike$strength, pike$agility),
    c(8, 0, 8, 6, 4)
  )
})

test_that("champion attributes follow the player's level but never exceed 8", {
  for (level in c(1L, 4L, 9L, 20L, 45L)) {
    for (name in c("Soldier - Shield", "Soldier - Pike")) {
      champion <- champion_enemy(name, level)
      normal <- Enemy$new(as.list(read_table("enemies.csv")[read_table("enemies.csv")$name == name, ]), level)
      for (stat in c("health", "armour", "dexterity", "strength", "agility")) {
        expect_true(champion[[stat]] <= max(CHAMPION_STAT_CAP, normal[[stat]]), info = paste(name, level, stat))
        # never weaker than an ordinary enemy of that level
        expect_true(champion[[stat]] >= normal[[stat]], info = paste(name, level, stat))
        expect_equal(
          champion[[stat]], max(normal[[stat]], min(8, 2 * normal[[stat]])),
          info = paste(name, level, stat)
        )
      }
    }
  }
})

test_that("a champion can be given its own description", {
  champion <- champion_enemy("Soldier - Pike", 1L, "A very pointy man.")
  expect_equal(champion$description, "A very pointy man.")
})

test_that("the Imperial commander has every stat at 10 but twice the health", {
  commander <- commander_enemy()
  expect_equal(commander$name, "Imperial commander")
  expect_equal(
    c(commander$armour, commander$dexterity, commander$strength, commander$agility),
    rep(10, 4)
  )
  expect_equal(commander$health, 20)
  expect_equal(commander$health, COMMANDER_HEALTH_MULTIPLIER * COMMANDER_STAT)
  expect_match(commander$description, "war hammer")
})

test_that("every call to commander_enemy() gives a fresh, full-strength commander", {
  first <- commander_enemy()
  first$take_damage(7)
  expect_equal(first$health, commander_enemy()$health - 7)
  expect_equal(commander_enemy()$health, 20)
})

# ---- the locked gate ---------------------------------------------------------------

test_that("the castles and Conwy are marked points of interest with descriptions", {
  for (name in c("Conwy Castle", "Chirk Castle", "Powis Castle")) {
    expect_false(is.null(poi_description(name)), info = name)
  }
})

test_that("the first attempt to enter Conwy Castle is refused and starts the quest", {
  log <- local_ui()
  game <- conwy_game()
  at_conwy_gate(game)
  expect_equal(siege(game)$status, "Hidden")

  expect_false(game$move("east"))

  expect_equal(game$world$pos, c(7L, 18L))
  expect_equal(siege(game)$status, "Active")
  expect_true("Storm Conwy Castle" %in% names(game$visible_quests()))
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "Shield of Chirk")
  expect_match(said, "Pike of Powis")
  expect_match(said, "Quest added")
})

test_that("Conwy stays shut while either champion lives, and says which", {
  log <- local_ui()
  game <- conwy_game()
  at_conwy_gate(game)
  game$move("east") # starts the quest

  expect_false(game$move("east"))
  expect_equal(game$world$pos, c(7L, 18L))

  quest <- siege(game)
  quest$shield_defeated <- TRUE
  log$said <- character()
  expect_false(game$move("east"))
  expect_match(paste(log$said, collapse = "\n"), "Pike of Powis")
})

test_that("only the castle tile is closed: the ground around it is not", {
  local_ui()
  local_rng(rep(FALSE, 10))
  game <- conwy_game()
  at_conwy_gate(game)
  expect_true(game$move("north")) # (6,18), a building tile beside the castle
})

test_that("the castles have no champions before the quest begins", {
  local_ui() # an unexpected fight would call the menu and fail
  game <- conwy_game()
  game$visit_poi("Chirk Castle")
  game$visit_poi("Powis Castle")
  expect_false(siege(game)$shield_defeated)
  expect_false(siege(game)$pike_defeated)
})

# ---- the champions -----------------------------------------------------------

start_siege <- function(game) {
  at_conwy_gate(game)
  game$move("east")
}

test_that("Chirk Castle holds a Soldier - Shield, and beating it is recorded", {
  log <- local_ui(menu = 1L)
  local_rng(TRUE)
  game <- conwy_game()
  start_siege(game)
  make_strong(game$player)
  fought <- NULL
  testthat::local_mocked_bindings(
    champion_enemy = function(name, level, description = NULL) {
      fought <<- name
      e <- Enemy$new(list(name = name, health = 1, armour = 0, dexterity = 1, strength = 1,
                          agility = 1, description = "."), 1L)
      e
    }
  )

  game$visit_poi("Chirk Castle")

  expect_equal(fought, "Soldier - Shield")
  expect_true(siege(game)$shield_defeated)
  expect_false(siege(game)$pike_defeated)
  expect_match(paste(log$said, collapse = "\n"), "Shield of Chirk")
})

test_that("Powis Castle holds a Soldier - Pike", {
  local_ui(menu = 1L)
  local_rng(TRUE)
  game <- conwy_game()
  start_siege(game)
  make_strong(game$player)
  fought <- NULL
  testthat::local_mocked_bindings(
    champion_enemy = function(name, level, description = NULL) {
      fought <<- name
      Enemy$new(list(name = name, health = 1, armour = 0, dexterity = 1, strength = 1,
                     agility = 1, description = "."), 1L)
    }
  )

  game$visit_poi("Powis Castle")

  expect_equal(fought, "Soldier - Pike")
  expect_true(siege(game)$pike_defeated)
})

test_that("a real champion is beaten with a strong enough player, and only counts once", {
  local_ui(menu = rep(1L, 3))
  local_rng(rep(TRUE, 3))
  game <- conwy_game()
  start_siege(game)
  make_strong(game$player)

  game$visit_poi("Chirk Castle")
  expect_true(siege(game)$shield_defeated)

  game$visit_poi("Chirk Castle") # quiet now: no second fight
  expect_true(siege(game)$shield_defeated)
})

test_that("fleeing a champion does not count, and the champion is full strength next time", {
  local_ui(menu = c(3L, 3L))
  local_rng(c(TRUE, TRUE))
  game <- conwy_game()
  start_siege(game)
  game$player$gold <- 50

  game$visit_poi("Powis Castle")
  game$visit_poi("Powis Castle")

  expect_false(siege(game)$pike_defeated)
})

test_that("beating both champions tells the player to return to Conwy", {
  log <- local_ui(menu = rep(1L, 2))
  local_rng(rep(TRUE, 2))
  game <- conwy_game()
  start_siege(game)
  make_strong(game$player)

  game$visit_poi("Chirk Castle")
  game$visit_poi("Powis Castle")

  expect_true(siege(game)$champions_defeated())
  expect_match(paste(log$said, collapse = "\n"), "Return to Conwy Castle")
  expect_match(siege(game)$description, "500 gold")
})

# ---- the bribe ---------------------------------------------------------------------

test_that("after the champions, the guards demand 500 gold, and refuse less", {
  log <- local_ui()
  game <- conwy_game()
  champions_beaten(game)
  at_conwy_gate(game)
  game$player$gold <- 499

  expect_false(game$move("east"))

  expect_equal(game$player$gold, 499)
  expect_false(siege(game)$bribed)
  expect_match(paste(log$said, collapse = "\n"), "Five hundred gold")
  expect_match(paste(log$said, collapse = "\n"), "You have 499 gold")
  expect_length(log$menus, 0L)
})

test_that("the player can decline to pay the guards", {
  local_ui(menu = 2L)
  game <- conwy_game()
  champions_beaten(game)
  at_conwy_gate(game)
  game$player$gold <- 800

  expect_false(game$move("east"))

  expect_equal(game$player$gold, 800)
  expect_false(siege(game)$bribed)
  expect_equal(game$world$pos, c(7L, 18L))
})

test_that("paying the guards takes 500 gold, opens the gate and starts the fight", {
  log <- local_ui(menu = c(1L, 3L))
  local_rng(TRUE) # the flee succeeds
  game <- conwy_game()
  champions_beaten(game)
  at_conwy_gate(game)
  game$player$gold <- 700

  expect_true(game$move("east"))

  expect_true(siege(game)$bribed)
  expect_equal(game$player$gold, 700 - CONWY_BRIBE - 20) # 10% lost fleeing
  expect_match(paste(log$said, collapse = "\n"), "Imperial commander")
})

test_that("the bribe is paid only once", {
  log <- local_ui(menu = c(1L, 3L, 3L))
  local_rng(c(TRUE, TRUE))
  game <- conwy_game()
  champions_beaten(game)
  at_conwy_gate(game)
  game$player$gold <- 700
  game$move("east") # pay, fight, flee
  expect_equal(game$world$pos, c(7L, 18L))
  gold_after_first <- game$player$gold

  game$move("east") # no second bribe, straight to the fight
  expect_equal(length(log$menus), 3L)
  expect_true(game$player$gold <= gold_after_first)
})

# ---- the commander --------------------------------------------------------------------

commander_ready <- function(game) {
  quest <- champions_beaten(game)
  quest$bribed <- TRUE
  at_conwy_gate(game)
  quest
}

test_that("she has dialogue before the fight, and the fight is against stats of 10", {
  log <- local_ui(menu = 3L)
  local_rng(TRUE)
  game <- conwy_game()
  commander_ready(game)
  game$player$gold <- 100
  seen <- NULL
  testthat::local_mocked_bindings(
    commander_enemy = function() {
      seen <<- Enemy$new(list(name = "Imperial commander", health = 10, armour = 10, dexterity = 10,
                              strength = 10, agility = 10, description = "."), COMMANDER_LEVEL)
      seen
    }
  )

  game$move("east")

  said <- paste(log$said, collapse = "\n")
  expect_match(said, "finish what we started")
  expect_equal(seen$name, "Imperial commander")
})

test_that("defeating her completes Liberate Gwynedd and the siege quest", {
  log <- local_ui(menu = rep(1L, 5))
  # five winning hits (4 damage each against her 20 health), with her missing in between
  local_rng(c(TRUE, rep(c(FALSE, TRUE), 4)))
  game <- conwy_game()
  quest <- commander_ready(game)
  make_strong(game$player)
  liberate <- game$quests[["Liberate Gwynedd"]]
  expect_equal(liberate$status, "Active")

  expect_true(game$move("east"))

  expect_equal(quest$status, "Complete")
  expect_true(quest$commander_defeated)
  expect_equal(liberate$status, "Complete")
  expect_match(liberate$description, "Gwynedd is free")
  said <- paste(log$said, collapse = "\n")
  expect_match(said, "Well struck")
  expect_match(said, "VICTORY")
  expect_match(said, "The Imperial commander is dead")
})

test_that("after her death Conwy Castle can be entered freely and holds no more fights", {
  local_ui()
  local_rng(rep(FALSE, 5))
  game <- conwy_game()
  quest <- commander_ready(game)
  quest$status <- "Complete"
  quest$commander_defeated <- TRUE

  expect_true(game$move("east"))
  expect_equal(game$world$pos, c(7L, 19L))
})

test_that("dying to her ends the game", {
  local_ui(menu = 1L)
  # a hit on her, then she hits back
  local_rng(c(TRUE, TRUE))
  game <- conwy_game()
  commander_ready(game)
  game$player$health <- 5
  game$player$max_health <- 5

  game$move("east")

  expect_true(game$over)
  expect_equal(siege(game)$status, "Active")
})

test_that("fleeing sends the player back out of the gate", {
  log <- local_ui(menu = 3L)
  local_rng(TRUE)
  game <- conwy_game()
  commander_ready(game)
  game$player$gold <- 100

  expect_true(game$move("east"))

  expect_equal(game$world$pos, c(7L, 18L))
  expect_match(paste(log$said, collapse = "\n"), "slam it")
})

test_that("a fleeing player finds the commander back at full health", {
  local_ui(menu = c(1L, 3L, 3L))
  # first fight: a hit lands, she misses, flee. second fight: flee at once
  local_rng(c(TRUE, FALSE, TRUE, TRUE))
  game <- conwy_game()
  commander_ready(game)
  game$player$gold <- 1000
  make_strong(game$player)
  game$player$gold <- 1000

  made <- list()
  real <- commander_enemy
  testthat::local_mocked_bindings(
    commander_enemy = function() {
      e <- real()
      made[[length(made) + 1L]] <<- e
      e
    }
  )

  game$move("east")
  damaged <- made[[1L]]$health
  game$move("east")

  expect_lt(damaged, 20)
  expect_length(made, 2L)
  expect_equal(made[[2L]]$health, 20)
  expect_false(identical(made[[1L]], made[[2L]]))
})

test_that("she is shown a shorter greeting on later visits", {
  log <- local_ui(menu = c(3L, 3L))
  local_rng(c(TRUE, TRUE))
  game <- conwy_game()
  commander_ready(game)
  game$player$gold <- 1000

  game$move("east")
  game$move("east")

  said <- paste(log$said, collapse = "\n")
  expect_equal(sum(grepl("finish what we started", log$said)), 1L)
  expect_match(said, "Back again")
})

# ---- the quest log and saving --------------------------------------------------------------

test_that("the quest log tracks the campaign", {
  local_ui()
  game <- conwy_game()
  quest <- siege(game)
  at_conwy_gate(game)
  game$move("east")
  expect_match(quest$description, "Defeated so far: none")

  quest$shield_defeated <- TRUE
  quest$describe()
  expect_match(quest$description, "Defeated so far: one")

  quest$pike_defeated <- TRUE
  quest$describe()
  expect_match(quest$description, "500 gold")

  quest$bribed <- TRUE
  quest$describe()
  expect_match(quest$description, "face the Imperial commander")
})

test_that("the campaign survives saving and loading", {
  local_ui()
  game <- local_game(conwy_game())
  at_conwy_gate(game)
  game$move("east")
  quest <- siege(game)
  quest$shield_defeated <- TRUE
  quest$bribed <- TRUE
  quest$commander_met <- TRUE

  path <- save_game("conwy", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  restored <- siege(get_game())
  expect_equal(restored$status, "Active")
  expect_true(restored$shield_defeated)
  expect_false(restored$pike_defeated)
  expect_true(restored$bribed)
  expect_true(restored$commander_met)
  expect_false(restored$commander_defeated)
})

test_that("Conwy Castle is reachable on the real map from the camp side", {
  world <- World$new()
  expect_equal(world$tile(7L, 19L)$poi, "Conwy Castle")
  expect_true(world$is_passable(7L, 19L))
})
