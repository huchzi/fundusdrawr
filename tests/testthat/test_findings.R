test_that("add_detachment stores limits and path", {
  x <- fundus("OD") |> add_detachment(from = 11, to = 2)

  expect_length(x$findings, 1)
  expect_equal(x$findings[[1]]$type, "detachment")
  expect_equal(x$findings[[1]]$from, 11)
  expect_equal(x$findings[[1]]$path, circle_path(11, 2))
})

test_that("round hole, laser and band are drawn", {
  svg <- fundus("OD") |>
    add_encircling_band() |>
    add_roundhole(clock = 6, eccentricity = 100) |>
    add_laser(clock = c(5.5, 6, 6.5), eccentricity = 110) |>
    as_svg() |>
    xml2::read_xml()
  xml2::xml_ns_strip(svg)

  expect_length(xml2::xml_find_all(svg, "//g[@id='lesions']/circle"), 2)
  expect_length(xml2::xml_find_all(svg, "//g[@id='lesions']/text"), 3)
})
