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
