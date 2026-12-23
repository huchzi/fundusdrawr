test_that("detachment draws a closed smooth curve", {
  parent <- xml2::xml_new_root("g")
  xml2::xml_add_child(parent, "g", id = "detachments")
  detachment_obj <- list(
    type = "detachment",
    path = data.frame(cx = c(100, 300, 300, 100), cy = c(100, 100, 300, 300))
  )

  detachment(detachment_obj, parent = parent)
  paths <- xml2::xml_find_all(parent, "./g[@id='detachments']/path")

  expect_equal(
    xml2::xml_attr(paths, "d"),
    "M 100,200 Q 100,100 200,100 Q 300,100 300,200 Q 300,300 200,300 Q 100,300 100,200 Z"
  )
})
