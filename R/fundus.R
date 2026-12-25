fundus <- function(eye = c("OD", "OS")) {
  structure(list(eye = match.arg(eye), findings = list()), class = "fundus")
}

as_svg <- function(x) {
  fundus_image(x$eye, x$findings)
}
