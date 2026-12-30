# Acht Laser- oder Kryoherde rund um einen Riss oder ein Rundforamen.
# finding: Befund in Einheiten der Zeichnung, surround: "laser" oder "cryo".
# Abstände: Median aus den Trainingsdaten
surround_marks <- function(finding) {
  size <- if (finding$type == "tear") finding$size else "small"
  distance <- c(small = 15, medium = 17, large = 24)[[size]]
  centre <- clock_to_xy(finding$clock, finding$eccentricity)
  angle <- 2 * pi * (0:7) / 8
  path <- data.frame(cx = centre$x + distance * sin(angle),
                     cy = centre$y - distance * cos(angle))
  list(type = finding$surround, path = path)
}

# Befund als Liste, bei Umstellung zusammen mit seinen Herden
with_marks <- function(finding) {
  if (is.null(finding$surround)) return(list(finding))
  list(finding, surround_marks(finding))
}

check_surround <- function(surround) {
  if (!is.null(surround) && !identical(surround, "laser") &&
      !identical(surround, "cryo")) {
    stop('surround must be "laser", "cryo" or NULL.', call. = FALSE)
  }
  surround
}
