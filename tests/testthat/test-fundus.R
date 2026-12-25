test_that("as_svg uses the clinical eccentricity scale", {
  at_equator <- fundus("OD") |> add_tear(clock = 3, eccentricity = 90)
  at_ora <- fundus("OD") |> add_tear(clock = 3, eccentricity = 120)

  expect_match(as_svg(at_equator), "rotate(90, 295, 200)", fixed = TRUE)
  expect_match(as_svg(at_ora), "rotate(90, 342, 200)", fixed = TRUE)
  expect_warning(as_svg(fundus("OD") |> add_tear(clock = 3)), "equator")
})
