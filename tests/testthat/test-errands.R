# ---- the specs themselves ---------------------------------------------------

test_that("every errand spec is complete and refers to real places and items", {
  poi_names <- read_table("pois.csv")$name
  item_names <- names(item_catalogue())

  names_seen <- vapply(ERRAND_SPECS, function(s) s$name, "")
  expect_false(anyDuplicated(names_seen) > 0L)

  for (spec in ERRAND_SPECS) {
    info <- spec$name
    expect_true(spec$giver %in% poi_names, info = info)
    expect_true(all(spec$gives %in% item_names), info = info)
    expect_true(is.numeric(spec$reward) && spec$reward > 0, info = info)
    for (field in c("intro", "reminder", "finished", "done")) {
      expect_true(length(spec[[field]]) > 0L && all(nzchar(spec[[field]])), info = paste(info, field))
    }
    for (step in spec$steps) {
      expect_true(step$kind %in% c("collect", "deliver", "visit", "defeat"), info = info)
      expect_true(nzchar(step$journal), info = info)
      expect_true(all(nzchar(step$text)), info = info)
      expect_true(all(step$gives %in% item_names), info = info)
      expect_true(all(step$needs %in% item_names), info = info)
      if (step$kind == "defeat") {
        expect_true(is.character(step$enemy) && step$count >= 1L, info = info)
      } else {
        expect_true(step$poi %in% poi_names, info = info)
      }
    }
  }
})

test_that("no placeholder location names remain, and the old ones are now quest locations", {
  poi_names <- read_table("pois.csv")$name
  expect_false(any(grepl("location [0-9]", poi_names)))

  used <- unique(unlist(lapply(ERRAND_SPECS, function(s) {
    c(s$giver, unlist(lapply(s$steps, function(st) st$poi)))
  })))
  expect_true(all(c("Cwm Idwal", "Dinas Emrys", "Tryfan", "The Wyddfa Mountain barrow",
                    "Tomen y Mur", "Caerhun") %in% used))
})

test_that("each errand quest is registered by default and hidden at the start", {
  game <- Game$new(world = make_world())
  for (spec in ERRAND_SPECS) {
    expect_equal(game$quests[[spec$name]]$status, "Hidden", info = spec$name)
    expect_false(spec$name %in% names(game$visible_quests()))
  }
})

test_that("all point-of-interest symbols are valid after the renaming", {
  pois <- read_table("pois.csv")
  expect_true(all(pois$symbol %in% 21:25))
  expect_false(anyDuplicated(pois$name) > 0L)
})

# ---- the engine, using a small toy quest -----------------------------------

toy_spec <- function() {
  list(
    name = "Toy", giver = "A", intro = "Intro.", gives = "Bone",
    reminder = "Reminder.", finished = "Finished.", reward = 25, done = "Done.",
    steps = list(
      list(kind = "collect", poi = "B", gives = "Rowan wood", journal = "Go to B.", text = "Took wood."),
      list(kind = "deliver", poi = "C", needs = c("Bone", "Rowan wood"), gives = "Keystone",
           journal = "Go to C.", missing = "Need both.", text = "Delivered."),
      list(kind = "defeat", enemy = "^Orc", count = 2L, gives = "Cell key",
           journal = "Kill orcs.", text = "Orcs dead."),
      list(kind = "visit", poi = "A", journal = "Back to A.", text = "Welcome back.")
    )
  )
}

toy_game <- function() {
  world <- make_world(matrix("Grass1", 3, 3), pois = list(A = c(1L, 1L), B = c(1L, 2L), C = c(1L, 3L)))
  Game$new(world = world, quests = list(Toy = ErrandQuest$new(toy_spec())))
}

test_that("a quest starts only at its giver, handing over its starting items", {
  log <- local_ui()
  game <- toy_game()
  quest <- game$quests$Toy

  game$visit_poi("B")
  expect_equal(quest$status, "Hidden")

  game$visit_poi("A")
  expect_equal(quest$status, "Active")
  expect_true("Bone" %in% game$player$items)
  expect_match(paste(log$said, collapse = "\n"), "Quest added")
  expect_match(paste(log$said, collapse = "\n"), "Bone added to your pack")
})

test_that("steps must be completed in order", {
  local_ui()
  game <- toy_game()
  quest <- game$quests$Toy
  game$visit_poi("A")

  game$visit_poi("C") # step 2 before step 1
  expect_equal(quest$step, 1L)

  game$visit_poi("B")
  expect_equal(quest$step, 2L)
  expect_true("Rowan wood" %in% game$player$items)
})

test_that("a delivery needs every item, and says so", {
  log <- local_ui()
  game <- toy_game()
  quest <- game$quests$Toy
  game$visit_poi("A")
  game$visit_poi("B")
  game$player$remove_item("Rowan wood")

  game$visit_poi("C")

  expect_equal(quest$step, 2L)
  expect_true(any(grepl("Need both", log$said)))
  expect_true("Bone" %in% game$player$items)
})

test_that("deliveries take the items and hand over replacements", {
  local_ui()
  game <- toy_game()
  game$visit_poi("A")
  game$visit_poi("B")
  game$visit_poi("C")

  expect_false(any(c("Bone", "Rowan wood") %in% game$player$items))
  expect_true("Keystone" %in% game$player$items)
})

test_that("defeat steps count only matching enemies and report progress", {
  log <- local_ui(menu = rep(1L, 4))
  local_rng(rep(TRUE, 4))
  game <- toy_game()
  quest <- game$quests$Toy
  for (poi in c("A", "B", "C")) game$visit_poi(poi)
  expect_equal(quest$step, 3L)

  game$fight(make_enemy(name = "Goblin"))
  expect_equal(quest$progress, 0L)

  game$fight(make_enemy(name = "Orc Chief"))
  expect_equal(quest$progress, 1L)
  expect_match(quest$description, "1 of 2 so far")
  expect_true(any(grepl("1 of 2 defeated", log$said)))

  game$fight(make_enemy(name = "Orc"))
  expect_equal(quest$step, 4L)
  expect_true("Cell key" %in% game$player$items)
})

test_that("fleeing or dying does not count towards a defeat step", {
  local_ui(menu = 3L)
  local_rng(TRUE)
  game <- toy_game()
  quest <- game$quests$Toy
  for (poi in c("A", "B", "C")) game$visit_poi(poi)

  game$fight(make_enemy(name = "Orc", health = 5))

  expect_equal(quest$progress, 0L)
})

test_that("finishing the last step pays the reward and the quest then says it is finished", {
  log <- local_ui(menu = rep(1L, 2))
  local_rng(rep(TRUE, 2))
  game <- toy_game()
  quest <- game$quests$Toy
  for (poi in c("A", "B", "C")) game$visit_poi(poi)
  game$fight(make_enemy(name = "Orc"))
  game$fight(make_enemy(name = "Orc"))
  gold_before <- game$player$gold # fights drop random gold

  game$visit_poi("A")

  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, gold_before + 25)
  expect_equal(quest$description, "Done.")
  expect_match(paste(log$said, collapse = "\n"), "Quest complete")

  log$said <- character()
  game$visit_poi("A")
  expect_equal(log$said, "Finished.")
  expect_equal(game$player$gold, gold_before + 25)
})

test_that("the giver repeats the reminder only when nothing else happened there", {
  log <- local_ui()
  game <- toy_game()
  game$visit_poi("A")
  log$said <- character()

  game$visit_poi("A")

  expect_equal(log$said, "Reminder.")
})

test_that("steps in the same place are completed in a single visit", {
  spec <- toy_spec()
  spec$steps <- list(
    list(kind = "visit", poi = "A", journal = "One.", text = "First."),
    list(kind = "visit", poi = "A", journal = "Two.", text = "Second.")
  )
  local_ui()
  game <- Game$new(
    world = make_world(matrix("Grass1", 3, 3), pois = list(A = c(1L, 1L))),
    quests = list(Toy = ErrandQuest$new(spec))
  )

  game$visit_poi("A")

  expect_equal(game$quests$Toy$status, "Complete")
  expect_equal(game$player$gold, 25)
})

test_that("errand quest state survives saving and loading", {
  local_ui(menu = rep(1L, 2))
  local_rng(rep(TRUE, 2))
  game <- local_game(Game$new(world = make_world()))
  quest <- game$quests[["The red and the white"]]
  game$visit_poi("Dinas Emrys")
  game$fight(make_enemy(name = "Afanc"))

  path <- save_game("errand", path = withr::local_tempdir())
  set_game(NULL)
  load_game(path)

  restored <- get_game()$quests[["The red and the white"]]
  expect_equal(restored$status, "Active")
  expect_equal(restored$step, 1L)
  expect_equal(restored$progress, 1L)
  expect_match(restored$description, "1 of 3 so far")
})

test_that("saves from before the errand quests existed still load", {
  game <- Game$new(world = make_world())
  saved <- game$to_list()
  saved$quests <- saved$quests[!names(saved$quests) %in% vapply(ERRAND_SPECS, function(s) s$name, "")]

  restored <- restore_game(saved)

  expect_equal(restored$quests[["The drover's letter"]]$status, "Hidden")
})

# ---- the six real quests, played through ------------------------------------

play <- function(game, ...) for (poi in c(...)) game$visit_poi(poi)

quest_of <- function(game, name) game$quests[[name]]

test_that("The drover's letter: Cwm Idwal -> Caernarfon -> Cwm Idwal", {
  log <- local_ui()
  game <- Game$new(world = make_world())
  quest <- quest_of(game, "The drover's letter")

  game$visit_poi("Cwm Idwal")
  expect_equal(quest$status, "Active")
  expect_true("Sealed letter" %in% game$player$items)

  game$visit_poi("Cwm Idwal")
  expect_match(paste(log$said, collapse = "\n"), "Gruffydd Ddu, in Caernarfon")

  game$visit_poi("Caernarfon City")
  expect_false("Sealed letter" %in% game$player$items)
  expect_true("Merchant's reply" %in% game$player$items)

  game$visit_poi("Cwm Idwal")
  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, 45)
  expect_false("Merchant's reply" %in% game$player$items)
})

test_that("The red and the white: three afanc, then back to Dinas Emrys", {
  local_ui(menu = rep(1L, 5))
  local_rng(rep(TRUE, 5))
  game <- Game$new(world = make_world())
  quest <- quest_of(game, "The red and the white")
  game$visit_poi("Dinas Emrys")

  game$fight(make_enemy(name = "Draig"))
  game$fight(make_enemy(name = "Gwyllgi")) # not the right creature
  expect_equal(quest$progress, 0L)
  for (i in 1:3) game$fight(make_enemy(name = "Afanc"))
  expect_equal(quest$step, 2L)
  expect_equal(quest$status, "Active")

  gold_before <- game$player$gold
  game$visit_poi("Dinas Emrys")
  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, gold_before + 70)
})

test_that("A harp for the hills: Tryfan -> Tomen y Mur -> Caerhun -> Tryfan", {
  log <- local_ui()
  game <- Game$new(world = make_world())
  quest <- quest_of(game, "A harp for the hills")

  game$visit_poi("Tryfan")
  game$visit_poi("Caerhun") # wrong order: the shaft is only collected second
  expect_false("Rowan wood" %in% game$player$items)

  game$visit_poi("Tomen y Mur")
  expect_true("Harp strings" %in% game$player$items)
  log$said <- character()
  game$visit_poi("Tryfan")
  expect_equal(quest$status, "Active") # still missing the shaft
  expect_true(any(grepl("rowan shaft from", log$said))) # Branwen's reminder

  game$visit_poi("Caerhun")
  expect_true("Rowan wood" %in% game$player$items)

  game$visit_poi("Tryfan")
  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, 90)
  expect_false(any(c("Harp strings", "Rowan wood") %in% game$player$items))
})

test_that("the harp's parts are found in the Imperial camp, in the north east", {
  quest <- ErrandQuest$new(ERRAND_SPECS[[which(vapply(ERRAND_SPECS, function(s) s$name, "") == "A harp for the hills")]])
  collects <- Filter(function(st) st$kind == "collect", quest$spec$steps)
  expect_setequal(vapply(collects, function(st) st$poi, ""), c("Tomen y Mur", "Caerhun"))

  pois <- read_table("pois.csv")
  for (poi in c("Tomen y Mur", "Caerhun")) {
    place <- pois[pois$name == poi, ]
    expect_true(place$row <= 15L && place$col >= 20L, info = poi) # the camp: east of the river, in the north
  }
})

test_that("no quest sends the player to hunt something that cannot be found where they are sent", {
  encounters <- read_table("encounters.csv")
  enemies <- read_table("enemies.csv")$name
  for (spec in ERRAND_SPECS) {
    for (step in spec$steps) {
      if (step$kind != "defeat") next
      targets <- enemies[grepl(step$enemy, enemies)]
      expect_true(length(targets) > 0L, info = spec$name)
      expect_true(any(targets %in% encounters$enemy), info = spec$name)
    }
  }
})

test_that("the afanc The red and the white asks for live on the mud of the camp", {
  encounters <- read_table("encounters.csv")
  expect_equal(unique(encounters$group[encounters$enemy == "Afanc"]), "Mud")

  world <- World$new()
  for (poi in c("Tomen y Mur", "Caerhun")) { # the camp's forts stand in mud
    i <- which(world$tiles$poi == poi)
    r <- world$tiles$row[[i]]; c <- world$tiles$col[[i]]
    around <- world$tiles$group[world$tiles$row %in% (r - 1):(r + 1) & world$tiles$col %in% (c - 1):(c + 1)]
    expect_true("Mud" %in% around, info = poi)
  }
})

test_that("The barrow's plunder: caves, Copperopolis, then the barrow", {
  local_ui()
  game <- Game$new(world = make_world())
  quest <- quest_of(game, "The barrow's plunder")

  game$visit_poi("The Wyddfa Mountain barrow")
  game$visit_poi("Copperopolis") # out of order: only the ingot's own business
  expect_false("Shield boss" %in% game$player$items)

  game$visit_poi("Ogofau caves")
  expect_true("Gold torc" %in% game$player$items)
  game$visit_poi("Copperopolis")
  expect_true("Shield boss" %in% game$player$items)

  game$visit_poi("The Wyddfa Mountain barrow")
  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, 120)
  expect_false(any(c("Gold torc", "Shield boss") %in% game$player$items))
})

test_that("The quartermaster's ledger: Tomen y Mur to Caernarfon", {
  local_ui()
  game <- Game$new(world = make_world())
  quest <- quest_of(game, "The quartermaster's ledger")

  game$visit_poi("Tomen y Mur")
  expect_true("Imperial ledger" %in% game$player$items)

  game$visit_poi("Caernarfon City")
  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, 140)
  expect_false("Imperial ledger" %in% game$player$items)
})

test_that("The gaol at Caerhun: three soldiers, free them, check on them at the farm", {
  local_ui(menu = rep(1L, 4))
  local_rng(rep(TRUE, 4))
  game <- Game$new(world = make_world())
  quest <- quest_of(game, "The gaol at Caerhun")
  game$visit_poi("Caerhun")

  game$fight(make_enemy(name = "Gwyllgi"))
  expect_equal(quest$progress, 0L)
  for (name in c("Soldier - Pike", "Soldier - Club", "Soldier - Shield")) {
    game$fight(make_enemy(name = name))
  }
  expect_true("Cell key" %in% game$player$items)

  game$visit_poi("Starting farm") # too early: the prisoners aren't free yet
  expect_equal(quest$step, 2L)

  game$visit_poi("Caerhun")
  expect_false("Cell key" %in% game$player$items)
  expect_equal(quest$step, 3L)

  gold_before <- game$player$gold
  game$visit_poi("Starting farm")
  expect_equal(quest$status, "Complete")
  expect_equal(game$player$gold, gold_before + 160)
})

test_that("the quest log shows the current step and progress", {
  log <- local_ui(menu = 1L)
  local_rng(TRUE)
  game <- local_game(Game$new(world = make_world()))
  game$visit_poi("Dinas Emrys")
  game$fight(make_enemy(name = "Afanc"))

  quests()

  shown <- gsub("\\s+", " ", paste(log$said, collapse = " "))
  expect_match(shown, "The red and the white [Active]", fixed = TRUE)
  expect_match(shown, "(1 of 3 so far.)", fixed = TRUE)
})

test_that("the rewards give a sensible spread of gold", {
  rewards <- vapply(ERRAND_SPECS, function(s) s$reward, numeric(1))
  expect_true(all(rewards >= 45 & rewards <= 160))
  # the far-flung camp quests pay more than the first mountain errand
  expect_gt(max(rewards), min(rewards))
})

test_that("Branwen asks for both items if the delivery step finds one missing", {
  log <- local_ui()
  game <- Game$new(world = make_world())
  play(game, "Tryfan", "Tomen y Mur", "Caerhun")
  game$player$remove_item("Rowan wood")
  log$said <- character()

  game$visit_poi("Tryfan")

  expect_equal(quest_of(game, "A harp for the hills")$status, "Active")
  expect_true(any(grepl("You have not got both", log$said)))
})
