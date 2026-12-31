test_that("as_svg uses the clinical eccentricity scale", {
  at_equator <- fundus("OD") |> add_tear(clock = 3, eccentricity = 90)
  at_ora <- fundus("OD") |> add_tear(clock = 3, eccentricity = 120)

  expect_match(as_svg(at_equator), "rotate(90, 295, 200)", fixed = TRUE)
  expect_match(as_svg(at_ora), "rotate(90, 342, 200)", fixed = TRUE)
  expect_warning(as_svg(fundus("OD") |> add_tear(clock = 3)), "equator")
})

test_that("as_json returns the findings as JSON", {
  json <- fundus("OS") |>
    add_tear("12:30", eccentricity = 100) |>
    add_laser(6, eccentricity = 110) |>
    as_json()
  doc <- RJSONIO::fromJSON(json, simplify = FALSE)

  expect_equal(doc$eyeSide, "OS")
  expect_equal(doc$objects[[1]]$clock, 0.5)
  expect_equal(doc$objects[[2]]$path[[1]]$eccentricity, 110)
})

test_that("fundus_from_list gives the same result as the DSL", {
  json <- '{"eye": "OS", "findings": [
    {"type": "detachment", "from": "11:00", "to": "12:30"},
    {"type": "tear", "clock": "12:15", "eccentricity": null},
    {"type": "laser", "clock": ["5:30", "6:00"], "eccentricity": 110}
  ]}'
  expected <- fundus("OS") |>
    add_detachment("11:00", "12:30") |>
    add_tear("12:15") |>
    add_laser(c("5:30", "6:00"), eccentricity = 110)

  expect_equal(fundus_from_list(RJSONIO::fromJSON(json, simplify = FALSE)), expected)
})

test_that("fundus_from_list requires a valid eye", {
  for (doc in list(list(), list(eye = NULL), list(eye = "left"), list(eyeSide = "OS"))) {
    expect_error(fundus_from_list(doc), "must be")
  }
})

test_that("as_json writes bullous detachments as highBullousDetachment", {
  type <- function(...) {
    x <- fundus("OD") |> add_detachment(...)
    RJSONIO::fromJSON(as_json(x), simplify = FALSE)$objects[[1]]$type
  }
  expect_equal(type(4, 8, bullous = TRUE), "highBullousDetachment")
  expect_equal(type(12, 12, bullous = TRUE), "highBullousDetachment")
  expect_equal(type(4, 8, bullous = FALSE), "detachment")
  expect_equal(type(4, 8), "detachment")
})

test_that("fundus_from_list reads a giant tear", {
  json <- '{"eye": "OD", "findings": [
    {"type": "giant_tear", "from": "10:00", "to": "2:00", "eccentricity": 105}
  ]}'
  expected <- fundus("OD") |> add_giant_tear(10, 2, eccentricity = 105)

  expect_equal(fundus_from_list(RJSONIO::fromJSON(json, simplify = FALSE)), expected)
})

test_that("as_json gives a giant tear by its centre and extent", {
  object <- function(from, to) {
    x <- fundus("OD") |> add_giant_tear(from, to, eccentricity = 105)
    RJSONIO::fromJSON(as_json(x), simplify = FALSE)$objects[[1]]
  }
  # Der Haskell-Parser erlaubt genau diese Felder
  expect_setequal(names(object(10, 2)), c("type", "clock", "eccentricity", "extent"))
  expect_equal(object(10, 2)$clock, 12)
  expect_equal(object(10, 2)$extent, 4)
  expect_equal(object("11:30", "3:30")$clock, 1.5)
})

test_that("fundus_from_list reads star folds as positions or range", {
  json <- '{"eye": "OD", "findings": [
    {"type": "star_fold", "clock": ["5:00", "6:30"], "eccentricity": 90},
    {"type": "star_fold", "clock": null, "from": "5:00", "to": "8:00",
     "eccentricity": null, "size": null}
  ]}'
  expected <- fundus("OD") |>
    add_star_fold(c(5, 6.5), eccentricity = 90) |>
    add_star_fold(from = 5, to = 8)

  expect_equal(fundus_from_list(RJSONIO::fromJSON(json, simplify = FALSE)), expected)
})

test_that("as_json leaves out star folds for now", {
  x <- fundus("OD") |> add_tear(4, eccentricity = 100)

  expect_equal(as_json(add_star_fold(x, 5, eccentricity = 90)), as_json(x))
})

test_that("fundus_from_list reports assumptions as warnings", {
  read <- function(assumptions) {
    json <- paste0('{"eye": "OD", "findings": [
      {"type": "lattice", "from": "11:30", "to": "1:30", "eccentricity": 100},
      {"type": "tear", "clock": "12:30", "eccentricity": 100}
    ], "assumptions": ', assumptions, '}')
    fundus_from_list(RJSONIO::fromJSON(json, simplify = FALSE))
  }
  expect_warning(read('["lattice 11:30-1:30, extent not stated"]'), "11:30-1:30")
  expect_silent(read("[]"))
  expect_silent(read("null"))
})
