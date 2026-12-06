test_that("a saved game restores to the same state", {
  local_ui()
  local_rng(FALSE)
  game <- local_game(Game$new())
  game$player$gold <- 77
  game$player$items <- c("Rusty sword", "Healing cawl")
  game$world$move_to(10L, 10L)
  game$visit_poi("Burned hamlet")
  game$visit_poi("Body of a soldier")

  dir <- withr::local_tempdir()
  path <- save_game("roundtrip", path = dir)
  expect_equal(basename(path), "roundtrip.RDS")

  set_game(NULL)
  expect_true(load_game(path))
  restored <- get_game()
  expect_equal(restored$to_list(), game$to_list())
})

test_that("save_game() adds .RDS only once and rejects bad directories", {
  local_ui()
  local_game(Game$new(world = make_world()))
  dir <- withr::local_tempdir()

  expect_equal(basename(save_game("a.rds", path = dir)), "a.RDS")
  expect_error(save_game("a", path = file.path(dir, "missing")), "does not exist")
})

test_that("save_game() needs a game in progress", {
  set_game(NULL)
  expect_error(save_game(), "No game in progress")
})

test_that("load_game() reports unreadable and invalid files without changing state", {
  log <- local_ui()
  game <- local_game(Game$new(world = make_world()))
  dir <- withr::local_tempdir()

  expect_false(load_game(file.path(dir, "nothing.RDS")))
  expect_match(paste(log$said, collapse = "\n"), "Failed to read")

  bad <- file.path(dir, "bad.RDS")
  saveRDS(list(a = 1), bad)
  expect_false(load_game(bad))
  expect_match(paste(log$said, collapse = "\n"), "not a valid save file")

  expect_identical(get_game(), game)
  expect_equal(log$redraws, 0L)
})

test_that("saves from the original environment-based format are migrated", {
  log <- local_ui()
  world <- data.frame(
    Longitude   = rep(1:30, each = 30),
    Latitude    = rep(1:30, 30),
    Seen        = FALSE,
    Current_loc = FALSE
  )
  start <- which(world$Longitude == 12 & world$Latitude == 7)
  world$Current_loc[start] <- TRUE
  world$Seen[c(start, start + 1L)] <- TRUE

  legacy <- list2env(list(
    enemy_lut     = NULL,
    combat_status = NULL,
    xp_table      = NULL,
    world         = world,
    player_stats  = data.frame(
      Level = 3, Experience = 130, Health = 6, Armour = 0, Dexterity = 2,
      Strength = 3, Agility = 1, Luck = 4, LevelUps = 1, MaxHealth = 12
    ),
    inventory = list(Gold = 25, Items = c("Rusty sword", "Healing cawl")),
    quests = data.frame(
      Name = c("Liberate Gwynedd", "Missing daughter"),
      Description = c("a", "b"),
      Status = c("Active", "Active"),
      Substatus = c(0, 1)
    )
  ), parent = globalenv())
  path <- file.path(withr::local_tempdir(), "legacy.RDS")
  saveRDS(legacy, path)

  expect_true(load_game(path))
  game <- get_game()
  withr::defer(set_game(NULL))

  expect_equal(game$world$pos, c(12L, 7L))
  expect_equal(which(game$world$tiles$seen), c(start, start + 1L))
  expect_equal(game$player$level, 3)
  expect_equal(game$player$max_health, 12)
  expect_equal(game$player$gold, 25)
  expect_equal(game$player$items, c("Rusty sword", "Healing cawl"))
  expect_equal(game$quests[["Missing daughter"]]$status, "Active")
  expect_true(game$quests[["Missing daughter"]]$locket_found)
})

test_that("new_game() starts a fresh game and draws the map", {
  log <- local_ui()
  withr::defer(set_game(NULL))

  new_game()

  expect_s3_class(.state$game, "Game")
  expect_equal(log$redraws, 1L)
  expect_match(paste(log$said, collapse = "\n"), "Steel clashes")
})
