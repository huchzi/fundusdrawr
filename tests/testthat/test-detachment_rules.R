test_that("detachment shape depends on the clock span", {
  expect_equal(detachment_shape(11, 2), "circle")    # genau 3 h
  expect_equal(detachment_shape(8, 12), "wedge")     # 4 h
  expect_equal(detachment_shape(12, 12), "wedge")    # total
})

test_that("eccentricity is converted to the SVG radius", {
  expect_equal(ecc_to_radius(c(0, 90, 120, 150)), c(0, 95, 142, 190))
  expect_equal(ecc_to_radius(105), 118.5)     # Mitte zwischen 90 und 120
  expect_true(is.na(ecc_to_radius(160)))      # außerhalb der Skala
})

test_that("circle boundary runs from ora to ora", {
  b <- circle_boundary(11, 2)
  expect_equal(b$eccentricity[c(1, 41)], c(120, 120))
  expect_equal(b$clock[c(1, 41)], c(11, 2))
  expect_equal(b$clock[21], 0.5)                             # Sektormitte
  expect_equal(b$eccentricity[21], 45.8, tolerance = 0.01)   # tiefster Punkt
})

test_that("circle path is closed beyond the ora", {
  p <- circle_path(11, 2)
  start <- clock_to_xy(11, 142)                    # from an der Ora
  radius <- sqrt((p$cx - 200)^2 + (p$cy - 200)^2)

  expect_equal(c(p$cx[1], p$cy[1]), c(start$x, start$y))
  expect_equal(radius[42:62], rep(190, 21))        # äußerer Rand
  expect_false(anyNA(p))
})

test_that("wedge path runs through the disc", {
  od <- wedge_path("OD", 8, 1)
  os <- wedge_path("OS", 11, 4)
  expect_equal(c(od$cx[15], od$cy[15]), c(245, 195))
  expect_equal(c(os$cx[15], os$cy[15]), c(155, 195))
  expect_equal(nrow(wedge_path("OD", 12, 12)), 21)   # total: nur Außenrand
})
