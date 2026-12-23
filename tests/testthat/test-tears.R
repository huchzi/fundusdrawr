test_that("fundus_image combines two objects in order", {
  tear1 <- list(type = "tear", clock = "3", eccentricity = 95, size = "large")
  tear2 <- list(type = "tear", clock = "6", eccentricity = 95, size = "small")

  # Erwartung: beide Risse einzeln gezeichnet
  parent <- xml2::xml_new_root("g")
  tear(tear1, parent)
  tear(tear2, parent)
  expected <- xml2::xml_attr(xml2::xml_children(parent), "d")

  svg <- xml2::read_xml(fundus_image("OD", list(tear1, tear2)))
  xml2::xml_ns_strip(svg)
  paths <- xml2::xml_find_all(svg, "//g[@id='lesions']/path")

  expect_length(paths, 2)
  expect_equal(xml2::xml_attr(paths, "d"), expected)
})
