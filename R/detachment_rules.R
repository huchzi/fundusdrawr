clock_span <- function(from, to) {
  span <- (to - from) %% 12
  if (span == 0) 12 else span
}

detachment_shape <- function(from, to) {
  if (clock_span(from, to) > 3) "wedge" else "circle"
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

# Von from gerade zur Papille und weiter nach to
wedge_path <- function(eye, from, to, n = 15) {
  outer <- outer_arc(from, to)
  if (clock_span(from, to) == 12) return(outer)   # totale Ablatio

  disc_x <- if (eye == "OD") 245 else 155
  disc_y <- 195
  ora <- clock_to_xy(c(from, to), ecc_to_radius(120))

  rbind(
    data.frame(cx = seq(ora$x[1], disc_x, length.out = n),
               cy = seq(ora$y[1], disc_y, length.out = n)),
    data.frame(cx = seq(disc_x, ora$x[2], length.out = n),
               cy = seq(disc_y, ora$y[2], length.out = n))[-1, ],
    outer
  )
}
