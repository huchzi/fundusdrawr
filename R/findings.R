add_finding <- function(x, ...) {
  x$findings <- c(x$findings, list(list(...)))
  x
}

add_lattice <- function(x, from, to, eccentricity = NULL) {
  add_finding(x, type = "lattice", from = from, to = to, eccentricity = eccentricity)
}

add_tear <- function(x, clock, eccentricity = NULL, size = "medium") {
  add_finding(x, type = "tear", clock = clock, eccentricity = eccentricity, size = size)
}

add_detachment <- function(x, from, to) {
  path <- if (detachment_shape(x$eye, from, to) == "wedge") {
    wedge_path(x$eye, from, to)
  } else {
    circle_path(from, to)
  }
  add_finding(x, type = "detachment", from = from, to = to, path = path)
}
