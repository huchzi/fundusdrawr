test_that("cryo draws a green C at each position", {
  parent <- xml2::xml_new_root("g")
  cryo(list(type = "cryo", clock = c(3, 6), eccentricity = 100), parent)
  marks <- xml2::xml_find_all(parent, "./text")

  expect_equal(xml2::xml_text(marks), c("C", "C"))
  expect_equal(xml2::xml_attr(marks, "x"), c("300", "200"))
  expect_equal(xml2::xml_attr(marks, "y"), c("200", "300"))
  expect_equal(xml2::xml_attr(marks, "fill"), c("green", "green"))
})

test_that("cryo is drawn, read from a list and written as a path", {
  x <- fundus("OD") |> add_cryo(c("12:30", "1:00"), eccentricity = 105)
  svg <- xml2::xml_ns_strip(xml2::read_xml(as_svg(x)))
  object <- RJSONIO::fromJSON(as_json(x), simplify = FALSE)$objects[[1]]
  doc <- list(eye = "OD", findings = list(
    list(type = "cryo", clock = list("12:30", "1:00"), eccentricity = 105)
  ))

  expect_length(xml2::xml_find_all(svg, "//g[@id='lesions']/text"), 2)
  expect_equal(fundus_from_list(doc), x)
  expect_equal(names(object), c("type", "path"))
  expect_equal(object$type, "cryo")
  expect_equal(object$path[[1]], list(clock = 0.5, eccentricity = 105))
})
