test_that("type = 'int' uses one color per group in every interaction plot", {
  set.seed(1)
  d <- data.frame(
    ev = factor(sample(0:1, 150, TRUE)),
    c3 = factor(sample(1:3, 150, TRUE)),
    c4 = factor(sample(1:4, 150, TRUE)),
    y = stats::runif(150)
  )
  m <- stats::lm(y ~ ev * c3 * c4, data = d)
  plots <- suppressWarnings(plot_model(m, type = "int"))

  for (p in plots) {
    layer <- ggplot2::ggplot_build(p)$data[[1]]
    expect_identical(
      length(unique(layer$colour)),
      length(unique(layer$group))
    )
  }
})
