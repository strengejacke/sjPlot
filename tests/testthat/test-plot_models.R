test_that("plot_models() keeps labels aligned with model coefficients", {
  response_names <- paste0("response_", seq_len(10))
  models <- lapply(seq_along(response_names), function(i) {
    model_data <- data.frame(x = seq_len(8), z = c(2, 2, 3, 3, 5, 5, 8, 8))
    term <- if (i == 2L) "z" else "x"
    response <- response_names[i]
    model_data[[response]] <- i * model_data[[term]] + rep(c(-2, 0, 0, 2), 2)
    lm(reformulate(term, response), data = model_data)
  })
  estimates <- vapply(models, function(model) unname(coef(model)[2L]), numeric(1))

  result <- suppressWarnings(
    plot_models(models, colors = "Set3"),
    classes = "lifecycle_warning_deprecated"
  )
  expect_equal(result$data$estimate, estimates, tolerance = 1e-8)
  expect_identical(as.character(result$data$group), response_names)
  expect_identical(levels(result$data$group), rev(response_names))

  custom_labels <- paste("Model", seq_along(models))
  filtered <- suppressWarnings(
    plot_models(models, colors = "Set3", m.labels = custom_labels, rm.terms = "z"),
    classes = "lifecycle_warning_deprecated"
  )
  expect_equal(filtered$data$estimate, estimates[-2L], tolerance = 1e-8)
  expect_identical(as.character(filtered$data$group), custom_labels[-2L])
  expect_identical(levels(filtered$data$group), rev(custom_labels[-2L]))
})

test_that("plot_models() labels the axis according to the transformation", {
  m1 <- glm(am ~ wt, data = mtcars, family = binomial())
  m2 <- glm(am ~ hp, data = mtcars, family = binomial())
  axis_title <- function(...) {
    suppressWarnings(plot_models(m1, m2, ...), classes = "lifecycle_warning_deprecated")$labels$y
  }

  expect_identical(axis_title(), "Odds Ratios")
  expect_identical(axis_title(transform = "exp"), "Odds Ratios")
  expect_identical(axis_title(transform = NULL), "Log-Odds")
})

test_that("plot_models() and plot_model() set the line type of the zero line", {
  m1 <- lm(mpg ~ wt + qsec, data = mtcars)
  m2 <- lm(mpg ~ hp + drat, data = mtcars)
  hline_type <- function(p) {
    lyr <- Filter(function(l) inherits(l$geom, "GeomHline"), p$layers)
    unique(vapply(lyr, function(l) l$aes_params$linetype, character(1)))
  }
  suppress <- function(x) suppressWarnings(x, classes = "lifecycle_warning_deprecated")
  expect_identical(hline_type(suppress(plot_models(m1, m2))), "solid")
  expect_identical(hline_type(suppress(plot_models(m1, m2, vline.type = "dashed"))), "dashed")
  expect_identical(hline_type(suppress(plot_model(m1, vline.type = "dotted"))), "dotted")
})
