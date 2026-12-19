CAWL_PRICE        <- 15
CAWL_STOCK        <- 15L
WELDFAWR_PRICE    <- 30
WELDFAWR_STOCK    <- 5L
BOMB_PRICE        <- 45
BOMB_STOCK        <- 10L
STEEL_SWORD_FULL_PRICE <- 500  # her usual price
STEEL_SWORD_PRICE      <- 300   # with the bronze sword handed in

TRADER_TEXT <- list(
  first = c(
    paste(
      "A patched canvas awning stretches over a handcart heaped with sacks, stoppered",
      "bottles and wrapped bundles. Behind it a shawled woman with a grey plait over",
      "one shoulder looks up from counting coins, and her face breaks into a wide smile."
    ),
    paste(
      "'Ah shwmae!' she says. 'Well, well. The Aeriaid, in the flesh, and looking like a",
      "wet week. Sit, sit. Everyone else has fled or died, so I'm all that's left of the",
      "market. Cawl for the road, a drop of weldfawr if you've the stomach for visions.",
      "No haggling.'"
    )
  ),
  again = list(
    paste(
      "'Ah shwmae again!' says the trader, brushing flour from her hands. 'Back for more?",
      "Good. Business is slow when the world is ending.'"
    ),
    paste(
      "'Ah shwmae, commander,' says the trader. 'Still alive. I'll mark it down in my",
      "ledger. What'll it be?'"
    ),
    paste(
      "'Ah shwmae!' calls the trader from behind her cart. 'Mind the bottles. Take your",
      "time, I'm not going anywhere.'"
    )
  ),
  farewell = list(
    "'Hwyl fawr,' says the trader. 'Come back in one piece. I hate losing a customer.'",
    "'Go well,' says the trader, and goes back to counting her coins."
  ),
  steel_hint = paste(
    "'I've a steel sword under the counter, from before the Empire came,' the trader says,",
    "eyeing your belt. 'But I won't sell it to someone swinging rusty iron. It'd be a waste",
    "of good steel. Get the blacksmith to forge you a bronze blade first, and prove you can",
    "carry a proper sword. Then we'll talk.'"
  ),
  steel_unlocked = paste(
    "The trader's eyes drop to the bronze sword at your hip. 'Now that's a blade. You've",
    "earned a look at what's under the counter.' She lifts a cloth to show a gleaming steel",
    "sword.'", STEEL_SWORD_FULL_PRICE, " gold, normally. But I'll tell you what. Hand me that bronze sword",
    "and ", STEEL_SWORD_PRICE, " gold, and she's yours. I can melt the bronze down for the next customer.'"
  ),
  steel_deal = paste(
    "'Remember,' says the trader, tapping the cloth over the steel sword, 'normally ",
    STEEL_SWORD_FULL_PRICE, " gold. But for you,", STEEL_SWORD_PRICE, " gold and that bronze sword of yours.'"
  ),
  nothing_bought = "'Just looking? Look all you like. Looking is free.'",
  sold_out = paste(
    "'Sold out, I'm afraid,' says the trader, spreading her hands over the empty crates.",
    "'Every last cawl, bomb and bottle. Come back when the next cart gets through, if it",
    "ever does.'"
  ),
  sold_out_but_steel = paste(
    "'And apart from that I'm sold out of everything,' says the trader. 'Come back with a",
    "bronze sword, Aeriaid.'"
  ),
  cleared_out = paste(
    "The trader counts the last coins into her purse and turns an empty crate over with a",
    "sigh. 'That's the lot,' she says. 'You've cleared me out. Hwyl fawr, Aeriaid.'"
  ),
  broke = "'Ah, no,' says the trader, shaking her head. 'You can't afford it.'"
)

# The trader's cart in market: unlimited healing cawl, a few weldfawr, and one
# steel sword, which she will only sell to someone already carrying the
# blacksmith's bronze sword, and which she takes in part exchange. Stock sold is remembered across saves.
TraderShop <- R6Class(
  "TraderShop",
  inherit = Quest,
  public = list(
    weldfawr_sold = 0L,
    bombs_sold    = 0L,
    cawls_sold    = 0L,
    steel_sold    = FALSE,
    steel_unlocked = FALSE,
    met           = FALSE,

    initialize = function() {
      super$initialize("The trader", "A trader sells supplies in Caernarfon.", status = "Hidden")
    },

    # A shop, not a quest the player needs to track.
    is_visible = function() FALSE,

    on_enter = function(game, poi) {
      if (poi == "Trader") private$serve(game)
      invisible(NULL)
    },

    # Is the player allowed to buy the steel sword? They must first have shown
    # they can handle a proper blade by getting the bronze one.
    steel_available_to = function(player) {
      !self$steel_sold && "Bronze sword" %in% player$items
    },

    # What is on offer now to `player`: a list of list(item, price, label).
    offers = function(player) {
      offers <- list()
      cawls_left <- CAWL_STOCK - self$cawls_sold
      if (cawls_left > 0L) {
        offers[[1L]] <- list(
          item = "Healing cawl", price = CAWL_PRICE,
          label = paste0("Healing cawl (", CAWL_PRICE, " gold, ", cawls_left, " left)")
        )
      }
      bombs_left <- BOMB_STOCK - self$bombs_sold
      if (bombs_left > 0L) {
        offers[[length(offers) + 1L]] <- list(
          item = "Hiraeth bomb", price = BOMB_PRICE,
          label = paste0(
            "Hiraeth bomb (", BOMB_PRICE, " gold, ", bombs_left, " left, ",
            HIRAETH_BOMB_DAMAGE, " damage, -", HIRAETH_BOMB_ARMOUR_LOSS, " armour in battle)"
          )
        )
      }
      left <- WELDFAWR_STOCK - self$weldfawr_sold
      if (left > 0L) {
        offers[[length(offers) + 1L]] <- list(
          item = "Weldfawr", price = WELDFAWR_PRICE,
          label = paste0("Weldfawr (", WELDFAWR_PRICE, " gold, ", left, " left)")
        )
      }
      if (self$steel_available_to(player)) {
        offers[[length(offers) + 1L]] <- list(
          item = "Steel sword", price = STEEL_SWORD_PRICE, trade_in = "Bronze sword",
          label = paste0(
            "Steel sword (", STEEL_SWORD_PRICE, " gold + your bronze sword, +",
            STEEL_SWORD_BONUS, " damage)"
          )
        )
      }
      offers
    },

    to_list = function() {
      list(
        status        = self$status,
        weldfawr_sold = self$weldfawr_sold,
        bombs_sold    = self$bombs_sold,
        cawls_sold    = self$cawls_sold,
        steel_sold    = self$steel_sold,
        steel_unlocked = self$steel_unlocked,
        met           = self$met
      )
    },

    restore = function(x) {
      super$restore(x)
      self$weldfawr_sold <- if (is.null(x$weldfawr_sold)) 0L else as.integer(x$weldfawr_sold)
      self$bombs_sold    <- if (is.null(x$bombs_sold)) 0L else as.integer(x$bombs_sold)
      self$cawls_sold    <- if (is.null(x$cawls_sold)) 0L else as.integer(x$cawls_sold)
      self$steel_sold    <- isTRUE(x$steel_sold)
      self$steel_unlocked <- isTRUE(x$steel_unlocked)
      self$met           <- isTRUE(x$met)
      invisible(self)
    }
  ),

  private = list(
    serve = function(game) {
      if (!self$met) {
        self$met <- TRUE
        ui_story(TRADER_TEXT$first)
      } else {
        ui_story(pick(TRADER_TEXT$again))
      }

      if (!self$steel_sold && !self$steel_available_to(game$player)) {
        ui_story(TRADER_TEXT$steel_hint)
      } else if (self$steel_available_to(game$player) && !self$steel_unlocked) {
        self$steel_unlocked <- TRUE
        ui_story(TRADER_TEXT$steel_unlocked)
      } else if (self$steel_available_to(game$player)) {
        ui_story(TRADER_TEXT$steel_deal)
      }

      bought <- FALSE
      cleared_out <- FALSE
      repeat {
        offers <- self$offers(game$player)

        # Nothing to sell: say so, rather than opening an empty menu.
        if (length(offers) == 0L) {
          ui_story(
            if (bought) {
              TRADER_TEXT$cleared_out
            } else if (!self$steel_sold) {
              TRADER_TEXT$sold_out_but_steel
            } else {
              TRADER_TEXT$sold_out
            }
          )
          cleared_out <- TRUE
          break
        }

        choice <- ui_menu(
          vapply(offers, function(o) o$label, character(1)),
          title = paste0("What will you buy? You have ", game$player$gold, " gold (0 to leave):")
        )
        if (choice == 0L) break
        if (private$sell(game, offers[[choice]])) bought <- TRUE
      }

      if (!cleared_out) {
        ui_story(if (bought) pick(TRADER_TEXT$farewell) else TRADER_TEXT$nothing_bought)
      }
      if (bought) ui_redraw_map(game)
      invisible(NULL)
    },

    # Returns TRUE if the sale went through.
    sell = function(game, offer) {
      player <- game$player
      if (player$gold < offer$price) {
        ui_story(TRADER_TEXT$broke)
        return(FALSE)
      }

      player$spend_gold(offer$price)
      if (!is.null(offer$trade_in)) player$remove_item(offer$trade_in)
      player$add_item(offer$item)
      if (offer$item == "Weldfawr") self$weldfawr_sold <- self$weldfawr_sold + 1L
      if (offer$item == "Hiraeth bomb") self$bombs_sold <- self$bombs_sold + 1L
      if (offer$item == "Healing cawl") self$cawls_sold <- self$cawls_sold + 1L
      if (offer$item == "Steel sword") self$steel_sold <- TRUE

      ui_say(
        "You buy a ", tolower(offer$item), " for ", offer$price, " gold",
        if (!is.null(offer$trade_in)) paste0(" and your ", tolower(offer$trade_in)),
        ". You have ", player$gold, " gold left."
      )
      TRUE
    }
  )
)
