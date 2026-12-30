#' Add findings to a fundus description
#'
#' These functions add one finding to a description created with [fundus()].
#' Positions are given in clock hours, 12 is at the top. Findings are drawn in
#' the order in which they are added, detachments always below the others.
#'
#' @param x A fundus description created with [fundus()].
#' @param clock Position as a time, either `"12:30"` or `12.5`, from 1:00 to
#'   12:59. `add_laser()`, `add_cryo()` and `add_star_fold()` accept several
#'   values. `add_star_fold()` takes either `clock` or `from` and `to`, which
#'   give about one fold per clock hour.
#' @param from,to Start and end as times (see `clock`), running clockwise. If
#'   both are equal, the finding covers the whole circumference.
#' @param eccentricity Distance from the centre on a clinical scale: 0 is the
#'   centre, 90 the equator, 120 the ora serrata. If `NULL`, 90 is used with a
#'   warning.
#' @param size `"small"`, `"medium"` or `"large"`.
#' @param bullous `TRUE` for a bullous detachment, drawn with a dark inner
#'   edge, `FALSE` if not bullous, `NULL` if not stated.
#' @param surround `"laser"` or `"cryo"` if the finding is surrounded with
#'   laser or cryotherapy lesions, `NULL` if not stated.
#' @return The fundus description with the finding added.
#' @seealso [as_svg()] to draw the description.
#' @examples
#' fundus("OS") |>
#'   add_encircling_band() |>
#'   add_detachment(from = 1, to = 5) |>
#'   add_lattice(from = 2, to = 4, eccentricity = 100) |>
#'   add_tear(clock = 3, eccentricity = 100, size = "large") |>
#'   add_roundhole(clock = 6, eccentricity = 110) |>
#'   add_laser(clock = c(5.5, 6.5), eccentricity = 110) |>
#'   as_svg()
#' @name findings
NULL

add_finding <- function(x, ...) {
  x$findings <- c(x$findings, list(list(...)))
  x
}

#' @rdname findings
#' @export
add_lattice <- function(x, from, to, eccentricity = NULL, surround = NULL) {
  check_single(from = from, to = to, eccentricity = eccentricity)
  eccentricity <- check_eccentricity(eccentricity)
  add_finding(x, type = "lattice", from = parse_clock(from, "from"),
              to = parse_clock(to, "to"), eccentricity = eccentricity,
              surround = check_surround(surround))
}

#' @rdname findings
#' @export
add_tear <- function(x, clock, eccentricity = NULL,
                     size = c("medium", "small", "large"), surround = NULL) {
  check_single(clock = clock, eccentricity = eccentricity)
  size <- match.arg(size)
  eccentricity <- check_eccentricity(eccentricity)
  add_finding(x, type = "tear", clock = parse_clock(clock), eccentricity = eccentricity,
              size = size, surround = check_surround(surround))
}

#' @rdname findings
#' @export
add_giant_tear <- function(x, from, to, eccentricity = NULL, surround = NULL) {
  check_single(from = from, to = to, eccentricity = eccentricity)
  eccentricity <- check_eccentricity(eccentricity)
  from <- parse_clock(from, "from")
  to <- parse_clock(to, "to")
  if (round(clock_span(from, to), 2) < 3) {
    warning("A giant tear usually spans at least 3 clock hours.", call. = FALSE)
  }
  add_finding(x, type = "giantTear", from = from, to = to,
              eccentricity = eccentricity, surround = check_surround(surround))
}

#' @rdname findings
#' @export
add_detachment <- function(x, from, to, bullous = NULL) {
  check_single(from = from, to = to)
  if (!is.null(bullous) && !isTRUE(bullous) && !isFALSE(bullous)) {
    stop("bullous must be TRUE, FALSE or NULL.", call. = FALSE)
  }
  from <- parse_clock(from, "from")
  to <- parse_clock(to, "to")
  path <- if (detachment_shape(x$eye, from, to) == "wedge") {
    wedge_path(x$eye, from, to)
  } else {
    circle_path(from, to)
  }
  add_finding(x, type = "detachment", from = from, to = to, path = path,
              bullous = bullous)
}

#' @rdname findings
#' @export
add_roundhole <- function(x, clock, eccentricity = NULL, surround = NULL) {
  check_single(clock = clock, eccentricity = eccentricity)
  eccentricity <- check_eccentricity(eccentricity)
  add_finding(x, type = "roundhole", clock = parse_clock(clock),
              eccentricity = eccentricity, surround = check_surround(surround))
}

#' @rdname findings
#' @export
add_laser <- function(x, clock, eccentricity = NULL) {
  eccentricity <- check_eccentricity(eccentricity)
  add_finding(x, type = "laser", clock = parse_clock(clock), eccentricity = eccentricity)
}

#' @rdname findings
#' @export
add_cryo <- function(x, clock, eccentricity = NULL) {
  eccentricity <- check_eccentricity(eccentricity)
  add_finding(x, type = "cryo", clock = parse_clock(clock), eccentricity = eccentricity)
}

#' @rdname findings
#' @export
add_star_fold <- function(x, clock = NULL, eccentricity = NULL,
                          size = c("medium", "small", "large"),
                          from = NULL, to = NULL) {
  check_single(from = from, to = to, eccentricity = eccentricity)
  size <- match.arg(size)
  eccentricity <- check_eccentricity(eccentricity)
  is_range <- is.null(clock) && !is.null(from) && !is.null(to)
  if (!is_range && (is.null(clock) || !is.null(from) || !is.null(to))) {
    stop("Give either clock or both from and to.", call. = FALSE)
  }
  clock <- if (is_range) {
    hourly_clocks(parse_clock(from, "from"), parse_clock(to, "to"))
  } else {
    parse_clock(clock)
  }
  for (position in clock) {
    x <- add_finding(x, type = "starFold", clock = position,
                     eccentricity = eccentricity, size = size)
  }
  x
}

#' @rdname findings
#' @export
add_encircling_band <- function(x) {
  add_finding(x, type = "encirclingBand")
}
