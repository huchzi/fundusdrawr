clock_to_xy <- function(clock, eccentricity) {
  angle <- 2 * pi * (clock %% 12) / 12
  cx <- 200 + eccentricity * sin(angle)
  cy <- 200 - eccentricity * cos(angle)
  list(x = cx, y = cy)
}

xy_to_clock_eccentricity <- function(cx, cy) {
  dx <- cx - 200
  dy <- 200 - cy
  eccentricity <- sqrt(dx^2 + dy^2)
  clock <- (atan2(dx, dy) %% (2 * pi)) * 12 / (2 * pi)
  clock <- ifelse(clock == 0, 12, clock)

  list(clock = clock, eccentricity = eccentricity)
}

ecc_to_radius <- function(eccentricity) {
  stats::approx(
    x = c(0, 90, 120, 150),
    y = c(0, 95, 142, 190),
    xout = eccentricity
  )$y
}


# Uhrzeit ("12:30" oder 12.5) prüfen und als Dezimalzahl zurückgeben
parse_clock <- function(clock, arg = "clock") {
  value <- clock
  if (is.character(clock)) {
    # Ungültiges wird NA und unten abgelehnt
    clock[!grepl("^[0-9]{1,2}(:[0-5][0-9])?$", clock)] <- NA
    value <- vapply(strsplit(clock, ":"), function(part) {
      sum(as.numeric(part) / c(1, 60)[seq_along(part)])
    }, numeric(1))
  }

  if (!is.numeric(value) || length(value) == 0 || anyNA(value) ||
      any(value < 1 | value >= 13)) {
    stop(arg, ' must be between 1:00 and 12:59, e.g. "12:30" or 12.5.',
         call. = FALSE)
  }
  value
}

# Klinische Exzentrizität prüfen; NULL heißt "nicht genannt"
check_eccentricity <- function(eccentricity) {
  if (is.null(eccentricity)) return(NULL)
  if (!is.numeric(eccentricity) || length(eccentricity) == 0 ||
      anyNA(eccentricity) || any(eccentricity < 0 | eccentricity > 150)) {
    stop("eccentricity must be a number from 0 (centre) to 150 (outer edge), ",
         "or NULL.", call. = FALSE)
  }
  eccentricity
}

# Mehrere Werte ablehnen, z. B. check_single(clock = clock)
check_single <- function(...) {
  values <- list(...)
  for (arg in names(values)) {
    if (length(values[[arg]]) > 1) {
      stop(arg, " must be a single value.", call. = FALSE)
    }
  }
}

# Umkehrung von ecc_to_radius(); rule = 2 fängt Rundungsfehler am Rand ab
radius_to_ecc <- function(radius) {
  stats::approx(
    x = c(0, 95, 142, 190),
    y = c(0, 90, 120, 150),
    xout = radius,
    rule = 2
  )$y
}

# Uhrzeit für das JSON-Schema: (0, 12] statt [1, 13)
document_clock <- function(clock) {
  clock <- round(clock, 2) %% 12
  ifelse(clock == 0, 12, clock)
}

# Etwa eine Position je Uhrzeit, gleichmäßig von from bis to
hourly_clocks <- function(from, to) {
  span <- clock_span(from, to)
  clock <- seq(from, from + span, length.out = round(span) + 1)
  unique(round((clock - 1) %% 12 + 1, 4))      # wieder in [1, 13)
}
