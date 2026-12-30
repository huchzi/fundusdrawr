test_that("star fold has seven rays around its position", {
  parent <- xml2::xml_new_root("g")
  starFold(list(clock = 6, eccentricity = 100, size = "medium"), parent)
  fold <- xml2::xml_find_first(parent, "./path")
  d <- xml2::xml_attr(fold, "d")

  expect_equal(xml2::xml_attr(fold, "transform"), "translate(200 300)")
  expect_length(strsplit(d, "M ")[[1]][-1], 7)
  expect_match(d, " 0,-15 ", fixed = TRUE)      # erster Strahl, Länge 15
})
