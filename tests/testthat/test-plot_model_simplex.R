test_that("show.simplex = FALSE removes simplex parameters of monotonic effects", {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_offline()
  model <- suppressMessages(try(insight::download_model("brms_mo1"), silent = TRUE))
  skip_if(is.null(model) || inherits(model, "try-error"), "Model could not be downloaded.")

  p <- plot_model(model)
  expect_true(any(grepl("^simo_mo", p$data$term)))
  expect_true("Simplex Parameters" %in% p$data$wrap.facet)

  p <- plot_model(model, show.simplex = FALSE)
  expect_false(any(grepl("^simo_mo", p$data$term)))
  expect_false("wrap.facet" %in% colnames(p$data))
  expect_gt(nrow(p$data), 0)
})
