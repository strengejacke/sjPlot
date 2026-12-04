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
