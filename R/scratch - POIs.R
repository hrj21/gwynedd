# game_state$world$Colour_vis <- game_state$world$Colour_base
# m <- map()[[2]]
# POI <- data.frame(
#   Latitude = c(22, 6, 11, 2, 4, 5, 13, 19, 28, 23, 26, 12, 2, 11, 10, 2, 29, 24, 29, 20),
#   Longitude = c(26, 20, 29, 30, 12, 4, 7, 7, 2, 15, 23, 19, 15, 2, 8, 7, 7, 11, 29, 22),
#   Location = c("Burned hamlet", "Caernarfon City", "Grave of Gelert", "Ogofau caves",
#                "Bridge to Yr Eryri", "The Wyddfa Mountain barrow", "N Bridge to camp",
#                "Conwy Castle", "Chirk Castle", "Powis Castle", "S Bridge to camp",
#                "Blacksmith", "Trader", "Ice location 1", "Ice location 2",
#                "Ice location 3", "Building location 1", "Building location 2",
#                "Starting farm", "Body of a soldier")
# )
# 
# m+ggplot2::geom_point(data=POI, ggplot2::aes(Latitude, Longitude), inherit.aes = FALSE)
# 
# move_to <- function(lat, long) {
#   game_state$world <- dplyr::mutate(
#     game_state$world,
#     Current_loc = dplyr::case_when(Latitude == lat & Longitude == long ~ TRUE, .default = FALSE),
#     Seen = dplyr::case_when(Latitude == lat & Longitude == long ~ TRUE, .default = Seen),
#     Colour_vis = dplyr::case_when(Latitude == lat & Longitude == long ~ Colour_base, .default = Colour_vis),
#     )
#   map()
# }
