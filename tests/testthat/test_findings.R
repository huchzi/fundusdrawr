test_that("add_detachment stores limits and path", {
  x <- fundus("OD") |> add_detachment(from = 11, to = 2)

  expect_length(x$findings, 1)
  expect_equal(x$findings[[1]]$type, "detachment")
  expect_equal(x$findings[[1]]$from, 11)
  expect_equal(x$findings[[1]]$path, circle_path(11, 2))
})

