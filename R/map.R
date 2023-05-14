#' map
#' @description Open the map of the realm of Gwynedd
#' @export
#'
map <- function() {

  # tick mark data for stats_plot_left
  tick_data <- tibble::tibble(
    expand.grid(0:3, 2:9),
    y    = Var1 - 0.05,
    yend = Var1 + 0.05
  )
  
  # error bar data for stats_plot_left
  errorbar_data <- tibble::tibble(
    x = 1,
    y = 0:3, 
    label = c("Luck", "Agility", "Strength", "Dexterity")
  )
  
  # stats_plot_left
  stats_plot_left <- tibble::tribble(
    ~y, ~x,
     3, game_state$player_stats$Dexterity,
     2, game_state$player_stats$Strength,
     1, game_state$player_stats$Agility,
     0, game_state$player_stats$Luck
  ) |> 
    ggplot2::ggplot(ggplot2::aes(x, y)) +
    ggplot2::geom_errorbarh(data = errorbar_data, ggplot2::aes(y = y), inherit.aes = FALSE, xmin = 1, xmax = 10, height = 0.2) +
    ggplot2::geom_text(data = errorbar_data, ggplot2::aes(label = label, y = y + 0.2), hjust = 0) +
    ggplot2::annotate(geom = "segment", x = 2, xend = 2, y = -0.05, yend = 0.05) +
    ggplot2::geom_segment(data = tick_data, ggplot2::aes(x = Var2, xend = Var2, y = y, yend = yend)) +
    ggplot2::geom_point(shape = 21, size = 3, col = "white", fill = "black") +
    ggplot2::coord_fixed(ratio = 12) +
    ggplot2:: scale_x_continuous(breaks = 1:10, labels = 1:10, expand = c(0.2, 0.2)) +
    ggplot2::theme_void()
  
  # stats_plot_right
  stats_plot_right <- tibble::tribble(
    ~x, ~y, ~text,
    1,   5, paste("Level\t\t",      game_state$player_stats$Level),
    1,   4, paste("Experience\t",   game_state$player_stats$Experience),
    1,   3, paste("Health\t\t",     game_state$player_stats$Health),
    1,   2, paste("Armour\t\t",     game_state$player_stats$Armour),
    1,   1, paste("Ambush prob.\t", round(0.2 - (game_state$player_stats$Luck / 120), 3)),
    1,   0, paste("Gold\t\t",      game_state$inventory$Gold)
  ) |> 
    ggplot2::ggplot(ggplot2::aes(x, y, label = text)) +
    ggplot2::geom_text(hjust = 0) +
    ggplot2::scale_x_continuous(limits = c(1, 5)) +
    ggplot2::scale_y_continuous(limits = c(-1, 5)) +
    ggplot2::theme_void()
  
  # get image for location 
  # TODO: MAKE DYNAMIC
  # photo <- jpeg::readJPEG(system.file("art", "4249673784_realistic_photo_of_inside_castle.png-1024x.jpg", package = "gwynedd"))
  photo <- sample(game_state$imgs, 1)[[1]]
  
  # create image plot
  photo_plot <- ggplot2::ggplot() +
    ggpubr::background_image(photo) + 
    ggplot2::coord_fixed() +
    ggplot2::theme(panel.background = ggplot2::element_blank())

  # get svg icon data for map_plot
  svg_loc <- system.file("icons", "sword_white_bold.svg", package = "gwynedd")
  svg_txt <- paste(readLines(svg_loc), collapse = "\n")
  svg_dat <- dplyr::filter(game_state$world, Current_loc)
  
  # map plot
  map_plot <- ggplot2::ggplot(game_state$world, ggplot2::aes(Latitude, Longitude, fill = Colour_vis)) +
    ggplot2::geom_tile(col = "black", linewidth = 0.5) +
    ggsvg::geom_point_svg(data = svg_dat, svg = svg_txt, size = 4, inherit.aes = FALSE, ggplot2::aes(Latitude, Longitude)) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_y_reverse() +
    ggplot2::coord_equal() +
    ggplot2::theme_void() +
    ggplot2::theme(panel.grid = ggplot2::element_blank())
  
  # define layout
  layout <- "
#BBBB##
ABBBBCC
ABBBBCC
ABBBBDD
#BBBB##
"
  
  # build patchwork
  patchwork::wrap_plots(stats_plot_left, map_plot, photo_plot, stats_plot_right) + 
    patchwork::plot_layout(design = layout)
}
