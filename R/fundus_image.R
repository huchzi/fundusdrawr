#' Create a fundus drawing
#'
#' Draws the findings in `objects` onto a fundus template and returns an SVG.
#'
#' @param eye_side `"OD"` (right eye) or `"OS"` (left eye).
#' @param objects A list of findings. Each finding is a list whose `type`
#'   names the drawing function: `"tear"`, `"roundhole"`, `"laser"`, `"cryo"`,
#'   `"lattice"`, `"giantTear"`, `"starFold"`, `"detachment"` or
#'   `"encirclingBand"`. Later findings are
#'   drawn on top of earlier ones, detachments always below the others.
#'   Use `list()` for an empty drawing.
#' @param clip If `TRUE`, findings are cut off at the ora serrata.
#' @param scale_image Scaling factor; 1 gives 400 x 400 pixels.
#' @param inverted If `TRUE`, the drawing is rotated by 180 degrees.
#' @param show_controls If `TRUE`, adds a rotate button for the Shiny app.
#' @return A character string containing the SVG.
#' @examples
#' tear1 <- list(type = "tear", clock = 1, eccentricity = 95, size = "large")
#' lattice1 <- list(type = "lattice", from = 12, to = 2, eccentricity = 95)
#' svg <- fundus_image("OD", list(lattice1, tear1))
#' @export
fundus_image <- function(eye_side, objects, clip = TRUE, scale_image = 1, inverted = FALSE, show_controls = FALSE) {
  h <- 400 * scale_image
  w <- 400 * scale_image

  fundus_template_xml <- create_template(
    eye_side,
    clip = clip,
    scale_image = scale_image,
    inverted = inverted,
    show_controls = show_controls
  )

  lesions <- xml2::xml_find_first(fundus_template_xml, ".//g[@id='lesions']")

  for (elem in objects) {
    render_fun <- get(elem$type, mode = "function")
    arguments <- names(formals(render_fun))
    stopifnot("obj" %in% arguments & "parent" %in% arguments)
    render_fun(obj = elem, parent = lesions)
  }
  xml_code <- as.character(fundus_template_xml)

  return(xml_code)
}
