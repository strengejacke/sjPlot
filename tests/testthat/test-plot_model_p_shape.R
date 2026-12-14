test_that("p.shape maps p-value levels to point shapes in plot_model()", {
  m <- stats::lm(mpg ~ wt + hp + qsec + drat, data = mtcars)
  p <- plot_model(m, p.shape = TRUE)
  pv <- summary(m)$coefficients[c("wt", "hp", "qsec", "drat"), 4]
  expected <- as.character(cut(
    pv, c(-Inf, 0.001, 0.01, 0.05, Inf),
    labels = c("p < 0.001", "p < 0.01", "p < 0.05", "n.s."), right = FALSE
  ))
  expect_true("shape" %in% names(ggplot2::ggplot_build(p)$data[[2]]))
  expect_identical(as.character(p$data$p.level)[match(names(pv), as.character(p$data$term))], expected)
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot2::ggplot_built")
})

test_that("custom p.threshold changes the legend labels", {
  m <- stats::lm(mpg ~ wt + hp, data = mtcars)
  p <- plot_model(m, p.shape = TRUE, p.threshold = c(0.1, 0.05, 0.01))
  expect_true(all(levels(p$data$p.level) == c("n.s.", "p < 0.1", "p < 0.05", "p < 0.01")))
})

test_that("p.shape = FALSE keeps the plot unchanged", {
  m <- stats::lm(mpg ~ wt + hp, data = mtcars)
  expect_null(plot_model(m)$data$p.level)
})
