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

test_that("simplex parameters of multivariate models lose the response prefix", {
  skip_if_not_installed("brms")
  model <- readRDS(testthat::test_path("fixtures", "brms_mv_mo.rds"))

  # brms names them e.g. "simo_y1_mom1[1]" and "bsp_y1_mom"
  p <- plot_model(model)
  terms <- as.character(p$data$term)
  expect_true(any(startsWith(terms, "simo_mom1")))
  expect_false(any(grepl("^(simo|bsp)_y[12]_", terms)))
  expect_true("Simplex Parameters" %in% p$data$wrap.facet)
  expect_identical(sort(unique(as.character(p$data$facet))), c("y1", "y2"))
})

test_that("show.simplex = FALSE removes simplex parameters of multivariate models", {
  skip_if_not_installed("brms")
  model <- readRDS(testthat::test_path("fixtures", "brms_mv_mo.rds"))

  p <- plot_model(model, show.simplex = FALSE)
  terms <- as.character(p$data$term)
  expect_false(any(startsWith(terms, "simo_")))
  expect_true(any(terms == "bsp_mom"))
  expect_true(any(terms == "x"))
  expect_false("wrap.facet" %in% colnames(p$data))
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

test_that("tab_model() puts simplex parameters of multivariate models in one section (#746)", {
  skip_if_not_installed("brms")
  model <- readRDS(testthat::test_path("fixtures", "brms_mv_mo.rds"))

  out <- tab_model(model, use.viewer = FALSE)$knitr
  expect_identical(lengths(regmatches(out, gregexpr("Monotonic Effects", out, fixed = TRUE))), 1L)
  expect_false(grepl("simo_y", out, fixed = TRUE))
  expect_false(grepl("bsp_", out, fixed = TRUE))

  # one row per simplex parameter, shared by both responses
  expect_identical(lengths(regmatches(out, gregexpr("simo_mom1[1]", out, fixed = TRUE))), 1L)
})

test_that("tab_model(show.simplex = FALSE) removes simplex parameters (#746)", {
  skip_if_not_installed("brms")
  model <- readRDS(testthat::test_path("fixtures", "brms_mv_mo.rds"))

  out <- tab_model(model, show.simplex = FALSE, use.viewer = FALSE)$knitr
  expect_false(grepl("simo_", out, fixed = TRUE))
  expect_false(grepl("Monotonic Effects", out, fixed = TRUE))
  expect_false(grepl("bsp_", out, fixed = TRUE))
  expect_true(grepl("Intercept", out, fixed = TRUE))
  expect_true(grepl("Observations", out, fixed = TRUE))

  # default keeps them
  out <- tab_model(model, use.viewer = FALSE)$knitr
  expect_true(grepl("simo_mom1[1]", out, fixed = TRUE))
})
