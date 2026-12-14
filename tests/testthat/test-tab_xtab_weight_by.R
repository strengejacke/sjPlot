test_that("tab_xtab() gives a clear error when a third variable is passed as weights", {
  data(efc, package = "sjPlot")
  expect_error(
    tab_xtab(efc$e42dep, efc$c172code, efc$c161sex),
    regexp = "weight.by",
    fixed = TRUE
  )
})

test_that("tab_xtab() checks the length of weight.by", {
  x <- c(1, 1, 2, 2)
  y <- c(1, 2, 1, 2)
  expect_error(tab_xtab(x, y, weight.by = c(1, 2)), regexp = "length", fixed = TRUE)
})

test_that("tab_xtab() accepts complete numeric weights", {
  x <- c(1, 1, 2, 2)
  y <- c(1, 2, 1, 2)
  expect_s3_class(tab_xtab(x, y, weight.by = c(1, 1, 2, 2)), "sjTable")
})
