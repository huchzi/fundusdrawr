#' Draw a star fold
#'
#' Adds a star fold (PVR) to a fundus drawing, shown as seven slightly curved
#' dark green rays. Usually called by [fundus_image()] for objects with
#' `type = "starFold"`.
#'
#' @param obj A list with `clock` (clock hours), `eccentricity` (distance from
#'   the centre in SVG units) and `size` (`"small"`, `"medium"` or `"large"`).
#' @param parent The xml2 node to which the fold is added (modified in place).
#' @keywords internal
starFold <- function(obj, parent) {
  r <- c(small = 10, medium = 15, large = 22)[[obj$size]]
  centre <- clock_to_xy(obj$clock, obj$eccentricity)
  angle <- 2 * pi * (0:6) / 7
  bend <- angle + 0.2      # Kontrollpunkt seitlich versetzt: gebogener Strahl
  rays <- paste0(
    "M 0,0 Q ", round(0.6 * r * sin(bend), 1), ",", round(-0.6 * r * cos(bend), 1),
    " ", round(r * sin(angle), 1), ",", round(-r * cos(angle), 1)
  )
  xml2::xml_add_child(parent, "path",
                      d = paste(rays, collapse = " "),
                      fill = "none", stroke = "darkgreen", `stroke-width` = "2",
                      `stroke-linecap` = "round",
                      transform = glue::glue("translate({centre$x} {centre$y})")
  )
}
