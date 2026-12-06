# Movement offsets as c(row change, column change). Row 1 is the north edge
# and column 1 the west edge of the map.
DIRECTIONS <- list(
  north     = c(-1L,  0L),
  northeast = c(-1L,  1L),
  east      = c( 0L,  1L),
  southeast = c( 1L,  1L),
  south     = c( 1L,  0L),
  southwest = c( 1L, -1L),
  west      = c( 0L, -1L),
  northwest = c(-1L, -1L)
)

BORDER_MESSAGES <- list(
  north = "The lands to the North are roamed by Y Gogledd, to venture too far would mean certain death.",
  south = "I am near the border to the Realms of Defon and Cernyw. We are at peace and I wish not to disturb this.",
  east  = "East lies the way to the Imperial capital. One day we will take it, but today we fight for Gwynedd.",
  west  = "To the West lies the land of the Gwyddelig. Fierce warriors indeed, but this fight is not theirs."
)

WATER_MESSAGE <- "The water is cold and dark, and swells violently. I would surely drown."
