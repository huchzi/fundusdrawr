clock_span <- function(from, to) {
  span <- (to - from) %% 12
  if (span == 0) 12 else span
}

detachment_shape <- function(eye, from, to) {
  span <- clock_span(from, to)
  temporal <- if (eye == "OD") 9 else 3

  # Abstand der Sektormitte von der temporalen Horizontalen
  offset <- (from + span / 2 - temporal + 6) %% 12 - 6
  limit <- if (abs(offset) <= 1) 4.5 else 3

  if (span > limit) "wedge" else "circle"
}

# Bogen am äußeren Rand, zurück von to nach from
outer_arc <- function(from, to, n = 21) {
  clock <- seq(to, to - clock_span(from, to), length.out = n)
  xy <- clock_to_xy(clock, ecc_to_radius(150))
  data.frame(cx = xy$x, cy = xy$y)
}

# Kreis auf der Kugel durch from und to an der Ora
circle_boundary <- function(from, to, centre = 95, ora = 120, n = 41) {
  rad <- pi / 180
  span <- clock_span(from, to)
  centre <- centre * rad
  ora <- ora * rad

  # Kreisradius: Winkelabstand vom Zentrum zu den Grenzen an der Ora
  cos_r <- cos(centre) * cos(ora) + sin(centre) * sin(ora) * cos(span * 15 * rad)
  r <- acos(cos_r)

  # Nur der Kreisbogen innerhalb der Ora; b = 0 zeigt zum hinteren Pol
  b_max <- acos((cos(ora) - cos(centre) * cos_r) / (sin(centre) * sin(r)))
  b <- seq(-b_max, b_max, length.out = n)

  ecc <- acos(cos(centre) * cos_r + sin(centre) * sin(r) * cos(b))
  phi <- atan2(sin(b) * sin(r) * sin(centre), cos_r - cos(centre) * cos(ecc))

  data.frame(
    clock = (from + span / 2 + phi / (30 * rad)) %% 12,
    eccentricity = ecc / rad
  )
}

circle_path <- function(from, to) {
  inner <- circle_boundary(from, to)
  xy <- clock_to_xy(inner$clock, ecc_to_radius(inner$eccentricity))
  rbind(data.frame(cx = xy$x, cy = xy$y), outer_arc(from, to))
}

# Bogen von Punkt 0 nach Punkt 1, in der Mitte nach außen gewölbt
wedge_leg <- function(x0, y0, x1, y1, bulge = 0.1, n = 15) {
  t <- seq(0, 1, length.out = n)
  h <- bulge * 4 * t * (1 - t)      # 0 an den Enden, bulge in der Mitte
  dx <- x1 - x0
  dy <- y1 - y0
  data.frame(cx = x0 + t * dx - h * dy, cy = y0 + t * dy + h * dx)
}

# Von from gewölbt zur Papille und weiter nach to
# bulge = 0: gerade Schenkel, benachbarte Winkel überlappen sich nicht
wedge_path <- function(eye, from, to, bulge = 0.1) {
  outer <- outer_arc(from, to)
  if (clock_span(from, to) == 12) return(outer)   # totale Ablatio

  disc_x <- if (eye == "OD") 245 else 155
  disc_y <- 195
  ora <- clock_to_xy(c(from, to), ecc_to_radius(120))

  rbind(
    wedge_leg(ora$x[1], ora$y[1], disc_x, disc_y, bulge),
    wedge_leg(disc_x, disc_y, ora$x[2], ora$y[2], bulge)[-1, ],
    outer
  )
}

# Totale bullöse Ablatio: total, nicht bullös, und vier bullöse Quadranten.
# Gibt immer eine Liste von Befunden zurück, andere Befunde unverändert
split_total_bullous <- function(finding, eye) {
  if (finding$type != "detachment" || !isTRUE(finding$bullous) ||
      clock_span(finding$from, finding$to) != 12) {
    return(list(finding))
  }
  finding$bullous <- FALSE
  quadrants <- lapply(c(12, 3, 6, 9), function(from) {
    list(type = "detachment", bullous = TRUE,
         # Lücke an der Ora, damit sich die konvexen Blasen nicht überlappen
         path = wedge_path(eye, from + 0.5, from + 2.5, bulge = 0.05))
  })
  c(list(finding), quadrants)
}
