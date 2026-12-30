test_that("eight marks surround a tear at a distance depending on its size", {
  marks <- function(...) {
    surround_marks(list(clock = 3, eccentricity = 95, surround = "cryo", ...))
  }
  distance <- function(m) sqrt((m$path$cx - 295)^2 + (m$path$cy - 200)^2)

  expect_equal(marks(type = "tear", size = "medium")$type, "cryo")
  expect_equal(distance(marks(type = "tear", size = "medium")), rep(17, 8))
  expect_equal(distance(marks(type = "tear", size = "large")), rep(24, 8))
  expect_equal(distance(marks(type = "roundhole")), rep(15, 8))
})

test_that("tears and round holes can be surrounded with laser or cryo", {
  marks <- function(x) {
    svg <- xml2::xml_ns_strip(xml2::read_xml(as_svg(x)))
    xml2::xml_text(xml2::xml_find_all(svg, "//g[@id='lesions']/text"))
  }
  x <- fundus("OD")
  expect_equal(marks(add_tear(x, 1, 100, surround = "cryo")), rep("C", 8))
  expect_equal(marks(add_roundhole(x, 1, 100, surround = "laser")), rep("L", 8))
  expect_length(marks(add_tear(x, 1, 100)), 0)
  expect_error(add_tear(x, 1, 100, surround = "ice"), "^surround must be")
  # Der Haskell-Parser erlaubt kein Feld "surround"
  expect_named(as_document(add_tear(x, 1, 100, surround = "cryo"))$objects[[1]],
               c("type", "clock", "eccentricity", "size"))
})

test_that("as_json gives the surrounding marks as an object of their own", {
  x <- fundus("OD") |>
    add_tear(12, eccentricity = 90, surround = "cryo") |>
    add_roundhole(3, eccentricity = 90)
  objects <- as_document(x)$objects

  expect_equal(vapply(objects, `[[`, "", "type"), c("tear", "roundhole", "cryo"))
  expect_length(objects[[3]]$path, 8)
  # erster Herd: 17 Einheiten über dem Riss
  expect_equal(objects[[3]]$path[[1]], list(clock = 12, eccentricity = 100.9))
})

test_that("lattice is surrounded on all sides, a giant tear only centrally", {
  radius <- function(type) {
    marks <- surround_marks(list(type = type, from = 11, to = 1,
                                 eccentricity = 100, surround = "laser"))
    round(sqrt((marks$path$cx - 200)^2 + (marks$path$cy - 200)^2))
  }
  expect_setequal(radius("lattice"), c(117, 83, 100))
  expect_equal(sum(radius("lattice") == 100), 2)      # je ein Herd an den Enden
  expect_setequal(radius("giantTear"), 80)
})

test_that("surround works for lattice and giant tear from input to JSON", {
  json <- '{"eye": "OD", "findings": [
    {"type": "lattice", "from": "5:00", "to": "7:00", "eccentricity": 90,
     "surround": "laser"},
    {"type": "giant_tear", "from": "10:00", "to": "2:00", "eccentricity": 110,
     "surround": "cryo"}
  ]}'
  x <- fundus_from_list(RJSONIO::fromJSON(json, simplify = FALSE))
  svg <- xml2::xml_ns_strip(xml2::read_xml(as_svg(x)))
  marks <- xml2::xml_text(xml2::xml_find_all(svg, "//g[@id='lesions']/text"))
  objects <- as_document(x)$objects

  expect_true(all(c("L", "C") %in% marks))
  expect_equal(vapply(objects, `[[`, "", "type"),
               c("lattice", "giantTear", "laser", "cryo"))
  expect_named(objects[[1]], c("type", "from", "to", "eccentricity"))
  expect_error(add_lattice(fundus("OD"), 5, 7, 90, surround = "ice"), "^surround")
})
