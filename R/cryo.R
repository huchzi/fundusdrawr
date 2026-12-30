#' Draw cryotherapy lesions
#'
#' Adds cryotherapy lesions to a fundus drawing, each shown as a green "C".
#' Usually called by [fundus_image()] for objects with `type = "cryo"`.
#'
#' @param obj A list describing one or more lesions, with the same elements
#'   as for [laser()].
#' @param parent The xml2 node to which the lesions are added (modified in
#'   place).
#' @return `parent`, invisibly.
#' @keywords internal
cryo <- function(obj, parent) {
  path <- laser_path(obj)      # gleiche Angaben wie beim Laser
  for (i in seq_len(nrow(path))) {
    xml2::xml_add_child(parent, "text", "C",
                        x = path$cx[i], y = path$cy[i],
                        fill = "green", `font-family` = "sans-serif", `font-weight` = "bold",
                        `font-size` = "14", `text-anchor` = "middle",
                        `dominant-baseline` = "middle"
    )
  }
  invisible(parent)
}
