#' map
#' @description Open the map of the realm of Gwynedd
#' @export
#'
map <- function() {
  
  svg_loc <- system.file("icons", "sword_white_bold.svg", package = "gwynedd")
  svg_txt <- paste(readLines(svg_loc), collapse = "\n")
  svg_dat <- dplyr::filter(game_state$map_layout, Current_loc)
  
  ggplot2::ggplot(game_state$map_layout, ggplot2::aes(Latitude, Longitude, fill = Colour_vis)) +
    ggplot2::geom_tile(col = "black", size = 0.5) +
    ggsvg::geom_point_svg(data = svg_dat, svg = svg_txt, size = 4, inherit.aes = FALSE, ggplot2::aes(Latitude, Longitude)) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_y_reverse() +
    ggplot2::coord_equal() +
    ggplot2::theme_void() +
    ggplot2::theme(panel.grid = ggplot2::element_blank())
}
