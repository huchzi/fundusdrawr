#' Draw a horseshoe tear
#'
#' Adds a horseshoe tear to a fundus drawing. Usually called by
#' [fundus_image()] for objects with `type = "tear"`.
#'
#' @param obj A list describing the tear:
#'   * `type`: `"tear"`.
#'   * `clock`: position in clock hours, 12 is at the top.
#'   * `eccentricity`: distance from the centre in SVG units.
#'     Defaults to 95 (equator) with a warning.
#'   * `size`: `"small"`, `"medium"` or `"large"`. Required.
#' @param parent The xml2 node to which the tear is added (modified in place).
#' @examples
#' tear1 <- list(type = "tear", clock = 1, eccentricity = 95, size = "large")
#' svg <- fundus_image("OD", list(tear1))
#' @keywords internal

tear <- function(obj, parent) {
  coords <- tear_coords(obj)

  cx <- coords$cx
  cy <- coords$cy
  angle <- coords$angle

  gr <- c(small = 9, medium = 12, large = 20)[[obj$size]]
  sr <- c(small = 6, medium = 8, large = 15)[[obj$size]]

  rotation <- glue::glue("rotate({angle * 180 / pi}, {cx}, {cy})")
  # Um die halbe Tiefe Richtung Ora, damit der Riss mittig auf der Position sitzt
  y <- cy - sr / 2
  path_d <- glue::glue("M{cx - sr},{y} A{gr},{gr} 0 0,0 {cx + sr},{y} A{sr},{sr} 0 0,1 {cx - sr},{y} Z")


  xml2::xml_add_child(parent,
    "path",
    d = path_d,
    fill = "red",
    stroke = "blue",
    `stroke-width` = "2",
    transform = rotation
  )
}

tear_coords <- function(obj) {
  if (is.null(obj$eccentricity)) {
    warning("Eccentricity not provided. Setting to default of 95.")
    eccentricity <- 95
  } else {
    eccentricity <- obj$eccentricity
  }

  uhr <- as.numeric(obj$clock)
  angle <- 2 * pi * (uhr %% 12) / 12
  cx <- 200 + eccentricity * sin(angle)
  cy <- 200 - eccentricity * cos(angle)

  list(clock = uhr, eccentricity = eccentricity, angle = angle, cx = cx, cy = cy)
}
