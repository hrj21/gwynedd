#' Travel around the map
#'
#' @description
#' `go()` moves one tile in any of the eight compass directions. The short
#' functions `n()`, `ne()`, `e()`, `se()`, `s()`, `sw()`, `w()` and `nw()` are
#' shortcuts for it. Water and the edges of the map cannot be crossed.
#'
#' @param direction One of `"north"`, `"northeast"`, `"east"`, `"southeast"`,
#'   `"south"`, `"southwest"`, `"west"` or `"northwest"`.
#'
#' @return Invisibly, `TRUE` if you moved and `FALSE` if something blocked you.
#' @examples
#' if (interactive()) {
#'   new_game()
#'   go("north")
#'
#'   # The short forms do the same thing:
#'   nw()
#'   e()
#' }
#' @rdname movement
#' @export
go <- function(direction = names(DIRECTIONS)) {
  direction <- match.arg(direction)
  get_game()$move(direction)
}

#' @rdname movement
#' @export
n <- function() go("north")

#' @rdname movement
#' @export
ne <- function() go("northeast")

#' @rdname movement
#' @export
e <- function() go("east")

#' @rdname movement
#' @export
se <- function() go("southeast")

#' @rdname movement
#' @export
s <- function() go("south")

#' @rdname movement
#' @export
sw <- function() go("southwest")

#' @rdname movement
#' @export
w <- function() go("west")

#' @rdname movement
#' @export
nw <- function() go("northwest")
