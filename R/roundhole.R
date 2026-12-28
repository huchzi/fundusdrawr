#' Draw a round hole
#'
#' Adds a round retinal hole to a fundus drawing. Usually called by
#' [fundus_image()] for objects with `type = "roundhole"`.
#'
#' @param obj A list describing the round hole:
#'   * `type`: `"roundhole"`.
#'   * `clock`: position in clock hours, 12 is at the top. Must be a number.
#'   * `eccentricity`: distance from the centre in SVG units. Required.
#' @param parent The xml2 node to which the hole is added (modified in place).
#' @examples
#' hole1 <- list(type = "roundhole", clock = 6, eccentricity = 100)
#' svg <- fundus_image("OD", list(hole1))
#' @keywords internal
roundhole <- function(obj, parent) {
  clock <- 30 * (obj$clock - 3) + 90
  ecc <- obj$eccentricity
  if (is.null(ecc)) {
    warning("Round hole: eccentricity set to default of 95.")
    ecc <- 95
  }

  # Transformationen analog zu rotateElement $ translateElement
  transform_str <- glue::glue("rotate({clock} 200 200) translate(0 -{ecc})")

  xml2::xml_add_child(parent,
    "circle",
    r = 5,
    cx = "200",
    cy = "200",
    fill = "red",
    stroke = "blue",
    `stroke-width` = "2",
    transform = transform_str
  )
}
