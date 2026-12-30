#' Draw a giant tear
#'
#' Adds a giant tear to a fundus drawing, shown as a crescent along the
#' circumference. Usually called by [fundus_image()] for objects with
#' `type = "giantTear"`.
#'
#' @param obj A list with `from` and `to` in clock hours (clockwise) and
#'   `eccentricity`, the distance from the centre in SVG units.
#' @param parent The xml2 node to which the tear is added (modified in place).
#' @keywords internal
giantTear <- function(obj, parent) {
  t <- seq(0, 1, length.out = 61)
  clock <- obj$from + t * clock_span(obj$from, obj$to)
  width <- 8 * sin(pi * t)      # halbe Breite, an den Enden 0
  outer <- clock_to_xy(clock, obj$eccentricity + width)
  inner <- clock_to_xy(rev(clock), obj$eccentricity - rev(width))

  xml2::xml_add_child(parent, "polygon",
                      points = paste(round(c(outer$x, inner$x), 1), round(c(outer$y, inner$y), 1),
                                     sep = ",", collapse = " "),
                      fill = "red", stroke = "blue", `stroke-width` = "2",
                      `stroke-linejoin` = "round"
  )
}
