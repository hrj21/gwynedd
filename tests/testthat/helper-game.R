# Replace console I/O for the duration of a test. Returns an environment that
# records what the game said and how many times the map was redrawn.
#   menu: integers returned by successive ui_menu() calls
local_ui <- function(menu = integer(), env = parent.frame()) {
  log <- new.env()
  log$said    <- character()
  log$redraws <- 0L
  log$menus   <- list()
  log$achieved <- character()
  queue <- menu

  testthat::local_mocked_bindings(
    ui_say = function(...) log$said <- c(log$said, paste0(..., collapse = "")),
    ui_story = function(...) log$said <- c(log$said, c(...)),
    ui_menu = function(choices, title = NULL) {
      log$menus <- c(log$menus, list(choices))
      if (length(queue) == 0L) stop("ui_menu() called more often than expected", call. = FALSE)
      answer <- queue[[1L]]
      queue <<- queue[-1L]
      answer
    },
    ui_redraw_map = function(game) log$redraws <- log$redraws + 1L,
    ui_achievement = function(a) log$achieved <- c(log$achieved, a$id),
    .env = env
  )
  log
}

# Make chance() return a fixed sequence of outcomes, and pick() always take the
# first element, so fights are deterministic.
local_rng <- function(chances, env = parent.frame()) {
  queue <- chances
  testthat::local_mocked_bindings(
    chance = function(p) {
      if (length(queue) == 0L) stop("chance() called more often than expected", call. = FALSE)
      outcome <- queue[[1L]]
      queue <<- queue[-1L]
      outcome
    },
    pick = function(x, prob = NULL) x[[1L]],
    .env = env
  )
  invisible(NULL)
}

# Install `game` as the game in progress, clearing it when the test ends.
local_game <- function(game, env = parent.frame()) {
  set_game(game)
  withr::defer(set_game(NULL), envir = env)
  invisible(game)
}

# A small hand-made world. `types` is a character matrix of terrain types.
make_world <- function(types = matrix("Grass1", 3, 3), start = c(2L, 2L), pois = list()) {
  terrain <- read_table("terrain.csv")
  type <- as.vector(t(types))
  idx <- match(type, terrain$type)
  tiles <- data.frame(
    row    = rep(seq_len(nrow(types)), each = ncol(types)),
    col    = rep(seq_len(ncol(types)), times = nrow(types)),
    type   = type,
    group  = terrain$group[idx],
    colour = terrain$colour[idx],
    poi    = NA_character_,
    symbol = NA_integer_,
    seen   = FALSE,
    stringsAsFactors = FALSE
  )
  for (name in names(pois)) {
    i <- (pois[[name]][[1L]] - 1L) * ncol(types) + pois[[name]][[2L]]
    tiles$poi[i] <- name
    tiles$symbol[i] <- 22L
  }
  World$new(tiles, start = start)
}

make_enemy <- function(health = 1, strength = 1, armour = 0, agility = 1, dexterity = 1,
                       name = "Test Beast") {
  Enemy$new(
    list(
      name = name, health = health, armour = armour, dexterity = dexterity,
      strength = strength, agility = agility, description = "A beast for testing."
    ),
    level = 1
  )
}

# How many healing cawls a new player starts with.
START_CAWLS <- sum(Player$new()$items == "Healing cawl")
