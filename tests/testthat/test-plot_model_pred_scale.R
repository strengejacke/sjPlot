test_that("se = TRUE draws standard error bars in marginal effects plots", {
  m <- stats::lm(mpg ~ wt, data = mtcars)
  ref <- ggeffects::ggpredict(m, "wt [2,3,4]")
  d <- plot_model(m, type = "pred", terms = "wt [2,3,4]", se = TRUE)$data
  expect_equal(d$conf.low, ref$predicted - ref$std.error, tolerance = 1e-6)
  expect_equal(d$conf.high, ref$predicted + ref$std.error, tolerance = 1e-6)
  d0 <- plot_model(m, type = "pred", terms = "wt [2,3,4]")$data
  expect_equal(d0$conf.low, ref$conf.low, tolerance = 1e-6)
})

test_that("se = TRUE works for glm on the response scale", {
  g <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  ref <- ggeffects::ggpredict(g, "wt [2,3]")
  d <- plot_model(g, type = "pred", terms = "wt [2,3]", se = TRUE)$data
  expect_equal(d$conf.low, stats::plogis(stats::qlogis(ref$predicted) - ref$std.error), tolerance = 1e-6)
})

test_that("pred.scale = 'link' shows log-odds", {
  g <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  d <- plot_model(g, type = "pred", terms = "wt [2,3]", pred.scale = "link")$data
  expect_equal(d$predicted, unname(stats::predict(g, data.frame(wt = c(2, 3)), type = "link")), tolerance = 1e-6)
  d0 <- plot_model(g, type = "pred", terms = "wt [2,3]")$data
  expect_true(all(d0$predicted >= 0 & d0$predicted <= 1))
})

test_that("se and pred.scale work for type = 'int'", {
  g <- stats::glm(am ~ wt * hp, data = mtcars, family = stats::binomial())
  p <- plot_model(g, type = "int", pred.scale = "link", se = TRUE)
  expect_s3_class(p, "ggplot")
  expect_true(any(p$data$predicted < 0))
})
