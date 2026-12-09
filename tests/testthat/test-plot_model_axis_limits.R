axis_limit_model <- function() {
  sample_data <- expand.grid(
    x1 = seq(-1, 2, length.out = 20),
    x2 = c(-1, 0, 1),
    replicate = 1:5
  )
  expected <- exp(1 + 0.4 * sample_data$x1 + 0.3 * sample_data$x2 + 0.5 * sample_data$x1 * sample_data$x2)
  sample_data$y <- floor(expected + sample_data$replicate / 5)
  stats::glm(y ~ x1 * x2, family = stats::poisson(), data = sample_data)
}

ribbon_data <- function(plot) {
  ribbon <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomRibbon"), logical(1)))
  ggplot2::ggplot_build(plot)$data[[ribbon]][, c("x", "ymin", "ymax")]
}

test_that("prediction limits preserve confidence ribbons", {
  model <- axis_limit_model()
  predictors <- c("x1 [all]", "x2 [-1,0,1]")
  limits <- c(0, 8)
  full <- plot_model(model, type = "pred", terms = predictors)
  zoomed <- suppressMessages(plot_model(model, type = "pred", terms = predictors, axis.lim = limits))

  expect_true(any(ribbon_data(full)$ymax > limits[2]))
  expect_identical(ribbon_data(zoomed), ribbon_data(full))
  expect_identical(zoomed$coordinates$limits$y, limits)
})

test_that("interaction limits preserve ribbons while setting both axes", {
  model <- axis_limit_model()
  limits <- list(c(-0.5, 1.5), c(0, 8))
  full <- plot_model(model, type = "int")
  zoomed <- suppressMessages(plot_model(model, type = "int", axis.lim = limits))

  expect_true(any(ribbon_data(full)$x < limits[[1]][1]))
  expect_true(any(ribbon_data(full)$ymax > limits[[2]][2]))
  expect_identical(ribbon_data(zoomed), ribbon_data(full))
  expect_identical(unname(zoomed$coordinates$limits), limits)
})

test_that("prediction limits apply to every plot when terms are omitted", {
  model <- axis_limit_model()
  limits <- c(0, 8)
  plots <- suppressMessages(plot_model(model, type = "pred", axis.lim = limits))

  expect_length(plots, 2)
  expect_identical(unname(lapply(plots, function(plot) plot$coordinates$limits$y)), rep(list(limits), 2))
})

test_that("coefficient and random-effects plots keep axis.lim as given", {
  skip_if_not_installed("lme4")
  y_scale <- function(plot) {
    suppressWarnings(plot, classes = "lifecycle_warning_deprecated")$scales$get_scales("y")
  }

  model <- suppressMessages(lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy))
  re <- y_scale(plot_model(model, type = "re", axis.lim = c(-0.5, 0.5), grid = FALSE)[[1]])
  expect_identical(re$limits, c(-0.5, 0.5))

  fit <- stats::lm(mpg ~ wt, data = mtcars)
  expect_identical(y_scale(plot_model(fit, axis.lim = c(-8, 0.5)))$limits, c(-8, 0.5))

  # narrow limits still get several breaks
  breaks <- y_scale(plot_model(fit, axis.lim = c(-0.1, 0.1)))$breaks
  expect_gt(sum(breaks >= -0.1 & breaks <= 0.1), 2)

  # exponentiated estimates on a log scale
  m1 <- stats::glm(am ~ wt, family = stats::binomial(), data = mtcars)
  m2 <- stats::glm(vs ~ mpg, family = stats::binomial(), data = mtcars)
  expect_equal(10^y_scale(plot_models(m1, m2, axis.lim = c(0.005, 100)))$limits, c(0.005, 100))
})
