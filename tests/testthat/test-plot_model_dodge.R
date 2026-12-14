test_that("plot_model dodges raw data together with the estimates", {
  skip_if_not_installed("ggeffects")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am)
  # full-rank model: every cyl x am combination has data
  m <- lm(mpg ~ cyl * am, data = d)
  p <- suppressWarnings(suppressMessages(
    plot_model(m, type = "pred", terms = c("cyl", "am"), show.data = TRUE, dodge = 0.3)
  ))
  built <- ggplot2::ggplot_build(p)$data
  raw <- built[[1]]
  expect_identical(nrow(raw), nrow(d))
  # raw data are not drawn at the 3 category positions only
  expect_gt(length(unique(round(raw$x, 3))), 3L)
  # raw data sit at the dodged positions of the estimates, because every
  # group has data in every category
  est <- built[[2]]
  expect_identical(sort(unique(round(raw$x, 3))), sort(unique(round(est$x, 3))))
})
