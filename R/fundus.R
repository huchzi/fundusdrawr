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
  findings <- do.call(c, lapply(x$findings, split_total_bullous, eye = x$eye))
  findings <- lapply(findings, to_drawing_units)
  fundus_image(x$eye, do.call(c, lapply(findings, with_marks)))
}

#' Convert a fundus description to JSON
#'
#' The result follows the "Fundus document" schema. Detachments are given as
#' a boundary path, bullous ones with the type `"highBullousDetachment"`,
#' times as decimal numbers above 0 and up to 12.
#' Star folds are currently left out.
#'
#' @param x A fundus description created with [fundus()].
#' @return A character string containing the JSON.
#' @seealso [as_svg()] to draw the description.
#' @examples
#' fundus("OD") |>
#'   add_tear(clock = "12:30", eccentricity = 100) |>
#'   as_json()
#' @export
as_json <- function(x) {
  RJSONIO::toJSON(as_document(x))
}

# Klinische Exzentrizität (Äquator 90, Ora 120) in Radius der Zeichnung
to_drawing_units <- function(finding) {
  if (!"eccentricity" %in% names(finding)) return(finding)

  finding <- fill_eccentricity(finding)
  finding$eccentricity <- ecc_to_radius(finding$eccentricity)
  finding
}

# Fehlende Exzentrizität durch den Äquator ersetzen
fill_eccentricity <- function(finding) {
  if ("eccentricity" %in% names(finding) && is.null(finding$eccentricity)) {
    warning(finding$type, ": eccentricity not given, using equator (90).",
            call. = FALSE)
    finding$eccentricity <- 90
  }
  finding
}

# Beschreibung als Liste nach dem JSON-Schema (Fundus document)
as_document <- function(x) {
  # Vorläufig ohne starFold, Haskell kennt den Typ noch nicht (siehe CLAUDE.md)
  findings <- Filter(function(finding) finding$type != "starFold", x$findings)
  findings <- lapply(findings, fill_eccentricity)
  surrounded <- Filter(function(finding) !is.null(finding$surround), findings)
  list(
    eyeSide = x$eye,
    objects = c(lapply(findings, to_document_object),
                lapply(surrounded, marks_object))
  )
}

# Herde einer Umstellung als eigenes laser- oder cryo-Objekt
marks_object <- function(finding) {
  marks <- surround_marks(to_drawing_units(finding))
  pos <- xy_to_clock_eccentricity(marks$path$cx, marks$path$cy)
  list(type = marks$type,
       path = polar_path(pos$clock, radius_to_ecc(pos$eccentricity)))
}

to_document_object <- function(finding) {
  finding <- fill_eccentricity(finding)

  if (finding$type == "detachment") {
    pos <- xy_to_clock_eccentricity(finding$path$cx, finding$path$cy)
    path <- polar_path(pos$clock, radius_to_ecc(pos$eccentricity))
    type <- if (isTRUE(finding$bullous)) "highBullousDetachment" else "detachment"
    return(list(type = type, path = path))
  }
  if (finding$type %in% c("laser", "cryo")) {
    path <- polar_path(finding$clock, finding$eccentricity)
    return(list(type = finding$type, path = path))
  }

  if (finding$type == "giantTear") {
    extent <- clock_span(finding$from, finding$to)
    return(list(type = "giantTear",
                clock = document_clock(finding$from + extent / 2),
                eccentricity = finding$eccentricity, extent = round(extent, 2)))
  }

  finding$surround <- NULL      # Haskell kennt das Feld nicht

  times <- intersect(c("clock", "from", "to"), names(finding))
  finding[times] <- lapply(finding[times], document_clock)
  finding
}

# Punkte als Liste von Uhrzeit und Exzentrizität, wie im JSON-Schema
polar_path <- function(clock, eccentricity) {
  Map(
    function(clock, eccentricity) list(clock = clock, eccentricity = eccentricity),
    document_clock(clock), round(eccentricity, 1),
    USE.NAMES = FALSE
  )
}

fundus_from_list <- function(doc) {
  add <- list(
    detachment = add_detachment, tear = add_tear, roundhole = add_roundhole,
    lattice = add_lattice, laser = add_laser, giant_tear = add_giant_tear,
    cryo = add_cryo, star_fold = add_star_fold,
    encircling_band = add_encircling_band
  )
  eye <- doc[["eye"]]
  if (!isTRUE(eye %in% c("OD", "OS"))) {
    stop('"eye" must be "OD" or "OS".', call. = FALSE)
  }
  x <- fundus(eye)
  for (note in doc$assumptions) {
    warning("Assumed, please check: ", note, call. = FALSE)
  }
  for (finding in doc$findings) {
    add_fun <- add[[finding$type]]
    if (is.null(add_fun)) stop("Unknown finding: ", finding$type, call. = FALSE)
    finding$type <- NULL
    # null weglassen, damit die Vorgaben der add_-Funktionen gelten
    arguments <- Filter(Negate(is.null), lapply(finding, unlist))
    x <- do.call(add_fun, c(list(x), arguments))
  }
  x
}
