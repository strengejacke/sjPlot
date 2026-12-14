test_that("show.simplex = FALSE removes simplex parameters of monotonic effects", {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_offline()
  model <- suppressMessages(try(insight::download_model("brms_mo1"), silent = TRUE))
  skip_if(is.null(model) || inherits(model, "try-error"), "Model could not be downloaded.")

  p <- plot_model(model)
  expect_true(any(startsWith(as.character(p$data$term), "simo_mo")))
  expect_true("Simplex Parameters" %in% p$data$wrap.facet)

  p <- plot_model(model, show.simplex = FALSE)
  expect_false(any(startsWith(as.character(p$data$term), "simo_mo")))
  expect_false("wrap.facet" %in% colnames(p$data))
  expect_gt(nrow(p$data), 0)
})

test_that("show.simplex = FALSE removes simplex parameters of multivariate models", {
  skip_if_not_installed("brms")
  model <- readRDS(testthat::test_path("fixtures", "brms_mv_mo.rds"))

  # the response is part of the parameter names, e.g. "simo_y1_mom1[1]"
  p <- plot_model(model)
  expect_true(any(startsWith(as.character(p$data$term), "simo_y1_mom1")))
  expect_true(any(startsWith(as.character(p$data$term), "simo_y2_mom1")))

  p <- plot_model(model, show.simplex = FALSE)
  expect_false(any(startsWith(as.character(p$data$term), "simo_")))
  expect_true(any(startsWith(as.character(p$data$term), "bsp_y1_mom")))
  expect_true(any(as.character(p$data$term) == "x"))
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})
