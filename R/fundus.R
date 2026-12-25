#' Describe the findings of a fundus
#'
#' Creates an empty fundus description. Add findings with the `add_` functions
#' and draw it with [as_svg()].
#'
#' @param eye `"OD"` (right eye, the default) or `"OS"` (left eye).
#' @return An object of class `fundus`.
#' @examples
#' fundus("OD") |>
#'   add_detachment(from = 11, to = 2) |>
#'   add_tear(clock = 1, eccentricity = 100) |>
#'   as_svg()
#' @export
fundus <- function(eye = c("OD", "OS")) {
  structure(list(eye = match.arg(eye), findings = list()), class = "fundus")
}

#' Draw a fundus description as SVG
#'
#' @param x A fundus description created with [fundus()].
#' @return A character string containing the SVG.
#' @seealso [fundus_image()] for more drawing options.
#' @export
as_svg <- function(x) {
  fundus_image(x$eye, lapply(x$findings, to_drawing_units))
}

# Klinische Exzentrizität (Äquator 90, Ora 120) in Radius der Zeichnung
to_drawing_units <- function(finding) {
  if (!"eccentricity" %in% names(finding)) return(finding)

  if (is.null(finding$eccentricity)) {
    warning(finding$type, ": eccentricity not given, using equator (90).",
            call. = FALSE)
    finding$eccentricity <- 90
  }
  finding$eccentricity <- ecc_to_radius(finding$eccentricity)
  finding
}
