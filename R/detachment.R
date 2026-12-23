#' Draw a retinal detachment
#'
#' Adds a retinal detachment to a fundus drawing, shown as a closed, smoothed
#' blue area. Usually called by [fundus_image()] for objects with
#' `type = "detachment"`.
#'
#' @param obj A list describing the detachment:
#'   * `type`: `"detachment"`.
#'   * `path`: a data frame with one row per boundary point and the columns
#'     `cx` and `cy`, in this order (SVG coordinates, centre at 200/200, `cy`
#'     increases downwards). At least 3 points are needed for an area. The
#'     points shape the curve, but it does not pass exactly through them.
#' @param radius,clip Currently not used.
#' @param parent The xml2 node to which the detachment is added (modified in
#'   place). Must contain a group with the id `"detachments"`.
#' @examples
#' # superotemporal detachment in a right eye
#' boundary <- data.frame(cx = c(200, 60, 20, 180), cy = c(10, 40, 200, 180))
#' svg <- fundus_image("OD", list(list(type = "detachment", path = boundary)))
#' @export
detachment <- function(obj, radius = 10, clip = TRUE, parent) {
  item <- obj$path
  if (!is.data.frame(item)) {
    xml2::xml_add_child(parent, "g")
    return()
  }

  if (nrow(item) == 0) {
    xml2::xml_add_child(parent, "g")
    return()
  }

  if (is.data.frame(item) && nrow(item) == 1) {
    x1 <- item$cx[1]
    y1 <- item$cy[1]
    new_elem <- xml2::xml_add_child(parent,
      "circle",
      cx = x1,
      cy = y1,
      r = 3,
      fill = "black"
    )
    return()
  }

  if (is.data.frame(item) && nrow(item) == 2) {
    x1 <- item$cx[1]
    y1 <- item$cy[1]
    x2 <- item$cx[2]
    y2 <- item$cy[2]
    new_elem <- xml2::xml_add_child(parent,
      "path",
      d = glue::glue("M {x1},{y1} L {x2},{y2} Z"),
      stroke = "blue",
      `stroke-width` = "2",
      fill = "blue",
      `fill-opacity` = "0.5"
    )
    return()
  }

  # Hilfsfunktionen
  get_midpoint <- function(p1, p2) {
    c((p1[1] + p2[1]) / 2, (p1[2] + p2[2]) / 2)
  }

  # Punkte holen
  points <- item |>
    as.matrix()
  n <- nrow(points)
  if (n < 3) stop("Mindestens 3 Punkte für geschlossene Kurve nötig")

  # Punkte schließen
  points <- rbind(points, points[1, ]) # schließe Pfad

  path_commands <- c()

  for (i in 1:n) {
    p0 <- points[i, ]
    p1 <- points[i + 1, ]
    p_prev <- if (i == 1) points[n, ] else points[i - 1, ]

    # Einrückpunkte berechnen (einfache Methode)
    p0_in <- get_midpoint(p_prev, p0)
    p0_out <- get_midpoint(p0, p1)

    if (i == 1) {
      path_commands <- c(path_commands, glue::glue("M {p0_in[1]},{p0_in[2]}"))
    }

    # Bézierkurve von p0_in nach p0_out mit Kontrollpunkt p0
    path_commands <- c(
      path_commands,
      glue::glue("Q {p0[1]},{p0[2]} {p0_out[1]},{p0_out[2]}")
    )
  }

  path_string <- paste(path_commands, collapse = " ") |> paste("Z")

  detachments <- xml2::xml_find_first(parent, ".//g[@id='detachments']")

  xml2::xml_add_child(detachments,
    "path",
    d = path_string,
    stroke = "blue",
    `stroke-width` = "2",
    fill = "blue",
    `fill-opacity` = "1",
    `stroke-linejoin` = "round"
  )
}

# Helper functions --------------------------------------------------------
form_obj <- data.frame(
  n = 1:4,
  clock = c(10.5, 1.5, 4.5, 7.5),
  ecc = rep(50, 4)
)

clock_to_rad <- function(clock) {
  (clock %% 12) * 30 * pi / 180
}
