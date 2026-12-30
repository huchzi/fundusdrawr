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
#' @keywords internal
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
  if (n < 3) stop("At least 3 points are needed for a closed curve.")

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


  if (isTRUE(obj$bullous)) {
    # Innere Grenze: Punkte bis zur Ora. Eine totale Ablatio hat keine
    radius <- sqrt((item$cx - 200)^2 + (item$cy - 200)^2)
    inner <- item[radius <= ecc_to_radius(120) + 1, ]
    if (nrow(inner) > 1) {
      group <- xml2::xml_find_first(parent, ".//g[@id='bullous']")
      id <- paste0("bullous-", length(xml2::xml_find_all(group, "./polyline")) + 1)
      bullous_shade(group, inner, path_string, id)
    }
  }

}

# Dunkler, weicher Rand der bullösen Ablatio entlang der inneren Grenze.
# inner: Punkte der Grenze ohne Ora, d: Umriss der Ablatio
bullous_shade <- function(parent, inner, d, id) {
  defs <- xml2::xml_add_child(parent, "defs")
  clip <- xml2::xml_add_child(defs, "clipPath", id = paste0(id, "-clip"))
  xml2::xml_add_child(clip, "path", d = d)
  blur <- xml2::xml_add_child(defs, "filter", id = paste0(id, "-blur"),
                              filterUnits = "userSpaceOnUse", x = 0, y = 0, width = 400, height = 400)
  xml2::xml_add_child(blur, "feGaussianBlur", stdDeviation = 8)

  xml2::xml_add_child(parent, "polyline",
                      points = paste(inner$cx, inner$cy, sep = ",", collapse = " "),
                      fill = "none", stroke = "#000050", `stroke-width` = 24,
                      `stroke-linecap` = "square", opacity = 0.65,
                      filter = paste0("url(#", id, "-blur)"),
                      `clip-path` = paste0("url(#", id, "-clip)")
  )
}
