test_that("named color vectors are used by position", {
  d <- mtcars
  d$am <- factor(d$am)
  m <- lm(mpg ~ hp * am, data = d)
  named <- c("Pitch Black" = "#000000", "Green" = "#006600")

  p <- plot_model(m, type = "pred", terms = c("hp", "am"), colors = named)
  layer <- ggplot2::ggplot_build(p)$data[[1]]
  expect_setequal(unique(layer$colour), c("#000000", "#006600"))

  p <- plot_model(m, type = "pred", terms = c("hp", "am"), colors = unname(named))
  layer_unnamed <- ggplot2::ggplot_build(p)$data[[1]]
  expect_identical(layer$colour, layer_unnamed$colour)

  m2 <- lm(mpg ~ hp + wt, data = d)
  p <- plot_models(m, m2, colors = c(first = "#000000", second = "#006600"))
  point_layer <- ggplot2::ggplot_build(suppressWarnings(p))$data[[2]]
  expect_setequal(unique(point_layer$colour), c("#000000", "#006600"))
})
