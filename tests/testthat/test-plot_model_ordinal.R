test_that("plot_model hides thresholds of ordinal models with show.intercept = FALSE", {
  skip_if_not_installed("MASS")
  m <- MASS::polr(ordered(gear) ~ wt + hp, data = mtcars, Hess = TRUE)
  p <- suppressWarnings(plot_model(m))
  expect_setequal(as.character(p$data$term), c("wt", "hp"))
  p <- suppressWarnings(plot_model(m, show.intercept = TRUE))
  expect_setequal(as.character(p$data$term), c("3|4", "4|5", "wt", "hp"))
})

test_that("plot_model hides thresholds of clm models with show.intercept = FALSE", {
  skip_if_not_installed("ordinal")
  m <- ordinal::clm(ordered(gear) ~ wt + hp, data = mtcars)
  p <- suppressWarnings(plot_model(m))
  expect_setequal(as.character(p$data$term), c("wt", "hp"))
})

test_that("plot_models hides thresholds of ordinal models with show.intercept = FALSE", {
  skip_if_not_installed("MASS")
  m <- MASS::polr(ordered(gear) ~ wt + hp, data = mtcars, Hess = TRUE)
  p <- suppressWarnings(plot_models(m))
  expect_setequal(as.character(p$data$term), c("wt", "hp"))
})
