#' Add findings to a fundus description
#'
#' These functions add one finding to a description created with [fundus()].
#' Positions are given in clock hours, 12 is at the top. Findings are drawn in
#' the order in which they are added, detachments always below the others.
#'
#' @param x A fundus description created with [fundus()].
#' @param clock Position in clock hours. `add_laser()` accepts several values.
#' @param from,to Start and end in clock hours, running clockwise. If both are
#'   equal, the finding covers the whole circumference.
#' @param eccentricity Distance from the centre on a clinical scale: 0 is the
#'   centre, 90 the equator, 120 the ora serrata. If `NULL`, 90 is used with a
#'   warning.
#' @param size `"small"`, `"medium"` or `"large"`. `"small"` and `"medium"`
#'   currently look the same.
#' @return The fundus description with the finding added.
#' @seealso [as_svg()] to draw the description.
#' @examples
#' fundus("OS") |>
#'   add_encircling_band() |>
#'   add_detachment(from = 1, to = 5) |>
#'   add_lattice(from = 2, to = 4, eccentricity = 100) |>
#'   add_tear(clock = 3, eccentricity = 100, size = "large") |>
#'   add_roundhole(clock = 6, eccentricity = 110) |>
#'   add_laser(clock = c(5.5, 6.5), eccentricity = 110) |>
#'   as_svg()
#' @name findings
NULL

add_finding <- function(x, ...) {
  x$findings <- c(x$findings, list(list(...)))
  x
}

#' @rdname findings
#' @export
add_lattice <- function(x, from, to, eccentricity = NULL) {
  add_finding(x, type = "lattice", from = from, to = to, eccentricity = eccentricity)
}

#' @rdname findings
#' @export
add_tear <- function(x, clock, eccentricity = NULL, size = "medium") {
  add_finding(x, type = "tear", clock = clock, eccentricity = eccentricity, size = size)
}

#' @rdname findings
#' @export
add_detachment <- function(x, from, to) {
  path <- if (detachment_shape(x$eye, from, to) == "wedge") {
    wedge_path(x$eye, from, to)
  } else {
    circle_path(from, to)
  }
  add_finding(x, type = "detachment", from = from, to = to, path = path)
}

#' @rdname findings
#' @export
add_roundhole <- function(x, clock, eccentricity = NULL) {
  add_finding(x, type = "roundhole", clock = clock, eccentricity = eccentricity)
}

#' @rdname findings
#' @export
add_laser <- function(x, clock, eccentricity = NULL) {
  add_finding(x, type = "laser", clock = clock, eccentricity = eccentricity)
}

#' @rdname findings
#' @export
add_encircling_band <- function(x) {
  add_finding(x, type = "encirclingBand")
}
