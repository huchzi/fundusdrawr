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

test_that("times are converted when a finding is added", {
  x <- fundus("OD") |>
    add_detachment(from = "11:00", to = "12:30") |>
    add_laser(clock = c("5:30", "6:00"))

  expect_equal(x$findings[[1]]$to, 12.5)
  expect_equal(x$findings[[1]]$path, circle_path(11, 12.5))
  expect_equal(x$findings[[2]]$clock, c(5.5, 6))
})

test_that("every add function rejects invalid times", {
  x <- fundus("OD")
  expect_error(add_tear(x, clock = 0), "^clock must be")
  expect_error(add_roundhole(x, clock = 0), "^clock must be")
  expect_error(add_laser(x, clock = c(3, 14)), "^clock must be")
  expect_error(add_lattice(x, from = 0, to = 2), "^from must be")
  expect_error(add_detachment(x, from = 11, to = 13), "^to must be")
})

test_that("every add function rejects invalid eccentricities", {
  x <- fundus("OD")
  expect_error(add_tear(x, 1, eccentricity = 151), "^eccentricity must be")
  expect_error(add_roundhole(x, 1, eccentricity = -1), "^eccentricity must be")
  expect_error(add_laser(x, 1, eccentricity = NA), "^eccentricity must be")
  expect_error(add_lattice(x, 1, 2, eccentricity = "100"), "^eccentricity must be")
})

test_that("limits and NULL are valid eccentricities", {
  expect_equal(check_eccentricity(c(0, 150)), c(0, 150))
  expect_null(check_eccentricity(NULL))
})

test_that("add_tear checks the size", {
  expect_equal(add_tear(fundus("OD"), 1)$findings[[1]]$size, "medium")
  expect_error(add_tear(fundus("OD"), 1, size = "huge"), "medium")
})

test_that("only laser accepts several positions", {
  x <- fundus("OD")
  expect_error(add_tear(x, c("1:00", "3:00")), "^clock must be a single")
  expect_error(add_roundhole(x, 1, eccentricity = c(90, 100)), "^eccentricity must be a single")
  expect_error(add_lattice(x, c(1, 2), 3), "^from must be a single")
  expect_error(add_detachment(x, 11, c(1, 2)), "^to must be a single")
  expect_equal(add_laser(x, c(1, 3))$findings[[1]]$clock, c(1, 3))
})

test_that("a bullous detachment is stored and drawn with a dark edge", {
  shades <- function(x) {
    svg <- xml2::xml_ns_strip(xml2::read_xml(as_svg(x)))
    length(xml2::xml_find_all(svg, "//g[@id='bullous']/polyline"))
  }
  x <- fundus("OD")
  expect_true(add_detachment(x, 4, 8, bullous = TRUE)$findings[[1]]$bullous)
  expect_equal(shades(add_detachment(x, 4, 8, bullous = TRUE)), 1)
  expect_equal(shades(add_detachment(x, 4, 8, bullous = FALSE)), 0)
  expect_equal(shades(add_detachment(x, 4, 8)), 0)
  expect_error(add_detachment(x, 4, 8, bullous = "ja"), "^bullous must be")
  expect_error(add_detachment(x, 4, 8, bullous = NA), "^bullous must be")
})

test_that("a total bullous detachment is drawn as total plus four quadrants", {
  count <- function(x, path) {
    svg <- xml2::xml_ns_strip(xml2::read_xml(as_svg(x)))
    length(xml2::xml_find_all(svg, path))
  }
  bullous <- fundus("OD") |> add_detachment(6, 6, bullous = TRUE)
  flat <- fundus("OD") |> add_detachment(6, 6)

  expect_length(bullous$findings, 1)                 # klinisch ein Befund
  expect_equal(count(bullous, "//g[@id='detachments']/path"), 5)
  expect_equal(count(bullous, "//g[@id='bullous']/polyline"), 4)
  expect_equal(count(flat, "//g[@id='detachments']/path"), 1)
  expect_equal(count(flat, "//g[@id='bullous']/polyline"), 0)
})

test_that("add_giant_tear stores and draws the tear, short ones with a warning", {
  x <- fundus("OD") |> add_giant_tear("10:20", "1:20", eccentricity = 105)
  svg <- xml2::xml_ns_strip(xml2::read_xml(as_svg(x)))

  expect_equal(x$findings[[1]]$type, "giantTear")
  expect_length(xml2::xml_find_all(svg, "//g[@id='lesions']/polygon"), 1)
  expect_silent(add_giant_tear(fundus("OD"), "10:20", "1:20", 105))
  expect_warning(add_giant_tear(fundus("OD"), 11, 1, 105), "at least 3")
  expect_error(add_giant_tear(fundus("OD"), 0, 3), "^from must be")
})

test_that("add_star_fold adds one fold per position or clock hour", {
  clocks <- function(...) {
    x <- add_star_fold(fundus("OD"), eccentricity = 90, ...)
    vapply(x$findings, `[[`, numeric(1), "clock")
  }
  expect_equal(clocks(c("5:00", "6:30")), c(5, 6.5))
  expect_equal(clocks(from = 5, to = 8), 5:8)
  expect_equal(clocks(from = 11, to = 2), c(11, 12, 1, 2))
  expect_length(clocks(from = 6, to = 6), 12)      # ganzer Umfang
  expect_error(clocks(), "either clock or")
  expect_error(clocks(5, from = 5, to = 8), "either clock or")
  expect_error(clocks(from = 5), "either clock or")
})
