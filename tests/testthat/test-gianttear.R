test_that("giant tear is a crescent along the circumference", {
  parent <- xml2::xml_new_root("g")
  giantTear(list(from = 10, to = 2, eccentricity = 100), parent)
  points <- xml2::xml_attr(xml2::xml_find_first(parent, "./polygon"), "points")
  xy <- read.table(text = strsplit(points, " ")[[1]], sep = ",")

  expect_equal(unlist(xy[1, ]), c(113.4, 150), ignore_attr = TRUE)    # 10 Uhr
  expect_equal(unlist(xy[61, ]), c(286.6, 150), ignore_attr = TRUE)   # 2 Uhr
  expect_equal(unlist(xy[31, ]), c(200, 92), ignore_attr = TRUE)      # vorderer Rand
  expect_equal(unlist(xy[92, ]), c(200, 108), ignore_attr = TRUE)     # hinterer Rand
})
