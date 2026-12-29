test_that("large tear at 3h", {
  parent <- xml2::xml_new_root("g")
  tear_obj <- list(clock = "3", eccentricity = 95, size = "large")

  tear(tear_obj, parent)
  path <- xml2::xml_find_first(parent, "./path")

  # Check path
  expect_equal(
    xml2::xml_attr(path, "d"),
    "M280,192.5 A20,20 0 0,0 310,192.5 A15,15 0 0,1 280,192.5 Z"
  )
  # Check rotation
  expect_equal(xml2::xml_attr(path, "transform"), "rotate(90, 295, 200)")
})
