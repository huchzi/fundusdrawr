#' Draw an encircling band
#'
#' Adds an encircling band (cerclage) to a fundus drawing, shown as a brown
#' ring just outside the equator. Usually called by [fundus_image()] for
#' objects with `type = "encirclingBand"`.
#'
#' @param obj A list with the single field `type`: `"encirclingBand"`. The
#'   position of the band is fixed.
#' @param parent The xml2 node to which the band is added (modified in place).
#' @examples
#' svg <- fundus_image("OD", list(list(type = "encirclingBand")))
#' @keywords internal
encirclingBand <- function(obj, parent) {
  xml2::xml_add_child(parent,
    "circle",
    cx = 200,
    cy = 200,
    r = 98,
    fill = "none",
    style = "stroke:brown;stroke-width:4px;"
  )
}
