test_that("coefficient plots use the active theme's major grid linewidth", {
  skip_if_not_installed("ggplot2", minimum_version = "3.4.0")

  original_theme <- ggplot2::theme_get()
  on.exit(ggplot2::theme_set(original_theme), add = TRUE)

  m1 <- stats::lm(mpg ~ wt + qsec, data = mtcars)
  m2 <- stats::lm(mpg ~ hp + drat, data = mtcars)
  zero_line_width <- function(plot) {
    reference_line <- vapply(plot$layers, function(layer) inherits(layer$geom, "GeomHline"), logical(1))
    ggplot2::ggplot_build(plot)$data[[which(reference_line)]]$linewidth
  }

  ggplot2::theme_set(
    ggplot2::theme_grey() +
      ggplot2::theme(panel.grid.major = ggplot2::element_line(linewidth = 0.8))
  )
  single <- suppressWarnings(plot_model(m1), classes = "lifecycle_warning_deprecated")
  expect_equal(zero_line_width(single), 1.2)

  ggplot2::theme_set(
    ggplot2::theme_grey() +
      ggplot2::theme(
        panel.grid = ggplot2::element_line(linewidth = 0.4),
        panel.grid.major = ggplot2::element_line(linewidth = ggplot2::rel(2))
      )
  )
  multiple <- suppressWarnings(plot_models(m1, m2), classes = "lifecycle_warning_deprecated")
  expect_equal(zero_line_width(multiple), 1.2)
})
