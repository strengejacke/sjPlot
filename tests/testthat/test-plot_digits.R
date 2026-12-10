labels_of <- function(p) {
  unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) {
    if ("label" %in% names(d)) as.character(d$label)
  }))
}

test_that("plot_xtab uses digits for percentage labels", {
  x <- factor(mtcars$cyl)
  g <- factor(mtcars$am)
  p1 <- labels_of(plot_xtab(x, g))
  expect_true(any(grepl("[.][0-9]%", p1)))
  p2 <- labels_of(plot_xtab(x, g, digits = 2))
  expect_true(any(grepl("[.][0-9][0-9]%", p2)))
  p0 <- labels_of(plot_xtab(x, g, digits = 0, show.n = FALSE))
  expect_false(any(grepl(".", p0, fixed = TRUE)))
})

test_that("plot_grpfrq uses digits for percentage labels", {
  p1 <- labels_of(plot_grpfrq(mtcars$carb, mtcars$am, show.prc = TRUE, show.n = FALSE))
  expect_true(any(grepl("[.][0-9]%", p1)))
  p2 <- labels_of(plot_grpfrq(mtcars$carb, mtcars$am, show.prc = TRUE, show.n = FALSE, digits = 2))
  expect_true(any(grepl("[.][0-9][0-9]%", p2)))
})
