test_that("ora outline is a closed wave with n teeth", {
  d <- ora_outline(n = 48)
  expect_match(d, "^M200\\.00,58\\.00 Q")     # Start: 12 Uhr, Radius 142
  expect_match(d, "Z$")
  expect_equal(lengths(regmatches(d, gregexpr("Q", d))), 48)
})
