#' Show the map
#'
#' @description Draws the map of the realm of Gwynedd alongside your stats.
#'
#' @return Invisibly, `NULL`.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   n()
#'   map()
#' }
#' @export
map <- function() {
  ui_redraw_map(get_game())
}

# Build the combined map + stats plot: the map fills the top, with trait
# gauges and a summary of the player's numbers in a strip underneath.
render_map <- function(game) {
  patchwork::wrap_plots(
    A = plot_world(game$world),
    B = plot_trait_gauges(game$player),
    C = plot_player_summary(game$player),
    design = "
AAAAA
AAAAA
AAAAA
AAAAA
AAAAA
AAAAA
BBCCC
BBCCC"
  )
}

plot_trait_gauges <- function(player) {
  gauges <- data.frame(
    x     = c(player$dexterity, player$strength, player$agility, player$luck),
    y     = 3:0,
    label = c("Dexterity", "Strength", "Agility", "Luck")
  )
  ticks <- expand.grid(y = 0:3, x = 2:9)

  ggplot2::ggplot(gauges, ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_errorbar(
      ggplot2::aes(y = .data$y, xmin = 1, xmax = TRAIT_MAX),
      orientation = "y", width = 0.2, inherit.aes = FALSE
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = 1, y = .data$y + 0.3, label = .data$label),
      hjust = 0, family = "mono", size = 3
    ) +
    ggplot2::geom_segment(
      data = ticks,
      ggplot2::aes(x = .data$x, xend = .data$x, y = .data$y - 0.1, yend = .data$y + 0.1)
    ) +
    ggplot2::geom_point(shape = 21, size = 3, col = "white", fill = "black") +
    ggplot2::scale_x_continuous(breaks = 1:TRAIT_MAX, expand = c(0.05, 0.05)) +
    ggplot2::scale_y_continuous(expand = c(0.1, 0.1)) +
    ggplot2::theme_void()
}

# The player's level, with the number of unspent level-ups beside it: "3 (+2)".
level_text <- function(player) {
  if (player$level_ups > 0L) paste0(player$level, " (+", player$level_ups, ")") else as.character(player$level)
}

plot_player_summary <- function(player) {
  labels <- c("Level", "Experience", "Health", "Armour", "Ambush prob.", "Gold")
  values <- c(
    level_text(player), player$experience,
    paste0(player$health, "/", player$max_health),
    player$total_armour(), round(player$ambush_probability(), 3), player$gold
  )
  position <- seq_along(labels) - 1L
  summary <- data.frame(
    x     = position %% 3L,
    y     = 4L - (position %/% 3L) * 3L,
    label = labels,
    value = as.character(values)
  )

  # Each value sits directly beneath its title, in a 3 x 2 grid.
  ggplot2::ggplot(summary, ggplot2::aes(x = .data$x)) +
    ggplot2::geom_text(
      ggplot2::aes(y = .data$y, label = .data$label),
      family = "mono", size = 3.5, colour = "grey30"
    ) +
    ggplot2::geom_text(
      ggplot2::aes(y = .data$y - 1, label = .data$value),
      family = "mono", size = 5, fontface = "bold"
    ) +
    ggplot2::scale_x_continuous(expand = c(0.2, 0.2)) +
    ggplot2::scale_y_continuous(expand = c(0.1, 0.1)) +
    ggplot2::theme_void()
}

plot_world <- function(world) {
  tiles <- world$tiles
  tiles$fill <- ifelse(tiles$seen, tiles$colour, "transparent")

  # Points of interest appear once their tile has been revealed, and stay.
  pois <- tiles[tiles$seen & !is.na(tiles$poi), ]
  player <- tiles[world$index(world$pos[[1L]], world$pos[[2L]]), ]

  ggplot2::ggplot(tiles, ggplot2::aes(.data$col, .data$row)) +
    ggplot2::geom_tile(
      ggplot2::aes(fill = .data$fill),
      col = "black", linewidth = 0.5, width = 1, height = 1
    ) +
    ggplot2::geom_point(
      data = pois,
      ggplot2::aes(shape = .data$symbol),
      fill = "white", colour = "black", size = 2.5, stroke = 0.8
    ) +
    ggplot2::geom_point(
      data = player,
      shape = 21, fill = "black", colour = "white", size = 3.5, stroke = 1
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_shape_identity() +
    ggplot2::scale_y_reverse() +
    ggplot2::coord_equal() +
    ggplot2::theme_void()
}
