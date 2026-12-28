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
