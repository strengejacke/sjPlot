test_that("std2 standardizes by two standard deviations", {
  skip_if_not_installed("datawizard")
  m <- lm(mpg ~ wt + hp, mtcars)
  est1 <- plot_model(m, type = "std")$data$estimate
  est2 <- plot_model(m, type = "std2")$data$estimate
  expect_equal(est2, 2 * est1, tolerance = 1e-8)
  expect_equal(
    est2,
    unname(coef(lm(scale(mpg) ~ I(scale(wt) / 2) + I(scale(hp) / 2), mtcars))[-1]),
    tolerance = 1e-8
  )
  est3 <- plot_models(m, std.est = "std2")$data$estimate
  expect_equal(est3, est2, tolerance = 1e-8)
})
