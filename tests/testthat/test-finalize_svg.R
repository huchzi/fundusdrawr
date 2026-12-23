test_that("fundus_image without objects returns the empty template", {
  svg <- xml2::read_xml(fundus_image("OD", list()))
  xml2::xml_ns_strip(svg)

  expect_equal(xml2::xml_name(svg), "svg")
  expect_equal(xml2::xml_attr(svg, "width"), "400")
  expect_equal(xml2::xml_attr(svg, "height"), "400")

  expect_length(xml2::xml_find_all(svg, "//path[@id='ora']"), 1)
  expect_length(xml2::xml_find_all(svg, "//g[@id='lesions']//path"), 0)
})
