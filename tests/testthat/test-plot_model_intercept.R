test_that("plot_model shows a sole fixed intercept by default", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = lme4::sleepstudy)

  result <- suppressWarnings(plot_model(fit, type = "est"))$data
  expect_identical(as.character(result$term), "(Intercept)")
  expect_equal(result$estimate, unname(lme4::fixef(fit)))

  hidden <- suppressWarnings(plot_model(fit, type = "est", show.intercept = FALSE))$data
  expect_equal(nrow(hidden), 0L)
})

test_that("plot_model still hides the intercept alongside other fixed terms", {
  fit <- stats::lm(mpg ~ wt + qsec, data = mtcars)
  result <- suppressWarnings(plot_model(fit, type = "est"))$data
  expect_identical(as.character(result$term), c("wt", "qsec"))
})
