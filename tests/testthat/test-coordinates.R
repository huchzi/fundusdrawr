test_that("parse_clock accepts times and decimal numbers", {
  expect_equal(parse_clock("12:30"), 12.5)
  expect_equal(parse_clock("6"), 6)
  expect_equal(parse_clock(12.5), 12.5)
  expect_equal(parse_clock(c("5:30", 6)), c(5.5, 6))   # R macht daraus Text
  expect_equal(parse_clock("1:00"), 1)                 # untere Grenze
  expect_equal(parse_clock("12:59"), 12 + 59 / 60)     # obere Grenze
})

test_that("parse_clock rejects invalid times", {
  invalid <- list("0:30", 0.5, 13, "12:75", "12.30", "abc", NA, NULL, c(3, 14))
  for (clock in invalid) {
    expect_error(parse_clock(clock), "between 1:00 and 12:59",
                 info = deparse(clock))
  }
  expect_error(parse_clock(13, arg = "from"), "^from must be")
})

test_that("radius_to_ecc reverses ecc_to_radius", {
  ecc <- c(0, 45, 90, 110, 120, 150)
  expect_equal(radius_to_ecc(ecc_to_radius(ecc)), ecc)
})
