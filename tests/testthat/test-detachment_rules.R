test_that("detachment shape depends on span and side", {
  expect_equal(detachment_shape("OD", 7, 11), "circle")   # temporal, 4 h
  expect_equal(detachment_shape("OS", 1, 5), "circle")    # dasselbe links
  expect_equal(detachment_shape("OS", 7, 11), "wedge")    # links nasal
  expect_equal(detachment_shape("OD", 5, 9), "wedge")     # bis zur Horizontalen
  expect_equal(detachment_shape("OD", 6, 12), "wedge")    # temporal, 6 h
  expect_equal(detachment_shape("OD", 11, 2), "circle")   # 3 h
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

test_that("wedge up to the temporal horizontal includes the macula", {
  p <- wedge_path("OD", 5, 9)
  leg <- p[15:29, ]                                  # Papille nach 9 Uhr
  y <- approx(leg$cx, leg$cy, xout = 202.75)$y       # Grenze auf Höhe der Fovea
  expect_lt(y, 186)                                  # oberhalb des Makulaflecks
})

test_that("the four blebs of a total bullous detachment do not overlap", {
  min_gap <- function(eye) {
    total <- add_detachment(fundus(eye), 12, 12, bullous = TRUE)$findings[[1]]
    blebs <- lapply(split_total_bullous(total, eye)[-1], `[[`, "path")
    disc <- blebs[[1]][15, ]
    angle <- function(p) atan2(p$cx - disc$cx, disc$cy - p$cy)
    # a: Schenkel Papille -> to, b: Schenkel from -> Papille der nächsten Blase
    gaps <- Map(function(a, b) {
      d <- outer(angle(b[1:14, ]), angle(a[16:29, ]), "-")
      min(atan2(sin(d), cos(d)))
    }, blebs, blebs[c(2, 3, 4, 1)])
    min(unlist(gaps))
  }
  expect_gt(min_gap("OD"), 0)
  expect_gt(min_gap("OS"), 0)
})
