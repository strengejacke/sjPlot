skip_on_cran()
skip_if_not_installed("ggeffects")

test_that("optional ggeffects plot arguments are dropped unless requested", {
  expect_null(sjPlot:::.optional_plot_args(list(a = NULL, b = FALSE)))
  expect_null(sjPlot:::.optional_plot_args(list()))
})

test_that("optional ggeffects plot arguments error if plot() lacks them", {
  expect_error(
    sjPlot:::.optional_plot_args(list(not_a_ggeffects_argument = TRUE)),
    regex = "newer version"
  )
  expect_identical(sjPlot:::.optional_plot_args(list(show_ci = TRUE)), list(show_ci = TRUE))
})
