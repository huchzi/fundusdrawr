# Acht Laser- oder Kryoherde rund um einen Riss oder ein Rundforamen.
# finding: Befund in Einheiten der Zeichnung, surround: "laser" oder "cryo".
# Abstände: Median aus den Trainingsdaten
surround_marks <- function(finding) {
  if (finding$type %in% c("lattice", "giantTear")) {
    return(list(type = finding$surround, path = arc_marks(finding)))
  }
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

# Herde entlang eines Bogens: Gitter ringsum, Riesenriss nur zentral
arc_marks <- function(finding) {
  span <- clock_span(finding$from, finding$to)
  row <- function(radius) {
    n <- max(2, round(span * pi / 6 * radius / 16) + 1)      # etwa alle 16 Einheiten
    clock <- finding$from + span * seq(0, 1, length.out = n)
    if (span == 12) clock <- clock[-n]                       # Anfang = Ende
    clock_to_xy(clock, radius)
  }
  r <- finding$eccentricity
  if (finding$type == "giantTear") {
    rows <- list(row(r - 20))
  } else {
    cap <- 17 * 6 / (pi * r)                                 # 17 Einheiten in Uhrzeiten
    ends <- clock_to_xy(c(finding$from - cap, finding$to + cap), r)
    rows <- list(row(r + 17), row(r - 17), if (span < 12) ends)
  }
  data.frame(cx = unlist(lapply(rows, `[[`, "x")),
             cy = unlist(lapply(rows, `[[`, "y")))
}
