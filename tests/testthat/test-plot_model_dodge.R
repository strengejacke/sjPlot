test_that("plot_model dodges raw data together with the estimates", {
  skip_if_not_installed("ggeffects")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$g <- factor(d$gear)
  m <- suppressWarnings(lm(mpg ~ cyl * g, data = d))
  p <- suppressWarnings(suppressMessages(
    plot_model(m, type = "pred", terms = c("cyl", "g"), show.data = TRUE, dodge = 0.3)
  ))
  built <- ggplot2::ggplot_build(p)$data
  raw <- built[[1]]
  expect_identical(nrow(raw), nrow(d))
  # raw data are not drawn at the 3 category positions only
  expect_gt(length(unique(round(raw$x, 3))), 3L)
  # estimates are dodged by the same offsets
  est <- built[[2]]
  expect_gt(length(unique(round(est$x, 3))), 3L)
})
