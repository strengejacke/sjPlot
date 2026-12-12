test_that("tab_fa uses factor.labels as column headers", {
  skip_if_not_installed("psych")
  skip_if_not_installed("GPArotation")
  fit <- suppressWarnings(suppressMessages(psych::fa(mtcars[, 1:7], nfactors = 2, fm = "minres")))
  out <- suppressWarnings(tab_fa(fit))
  expect_true(grepl(">Factor 1<", out$page.content, fixed = TRUE))
  expect_true(grepl(">Factor 2<", out$page.content, fixed = TRUE))

  out <- suppressWarnings(tab_fa(fit, factor.labels = colnames(fit$loadings)))
  expect_true(grepl(sprintf(">%s<", colnames(fit$loadings)[1]), out$page.content, fixed = TRUE))
  expect_true(grepl(sprintf(">%s<", colnames(fit$loadings)[2]), out$page.content, fixed = TRUE))
  expect_false(grepl("Factor 1", out$page.content, fixed = TRUE))

  out <- suppressWarnings(tab_fa(fit, factor.labels = c("Size", "Power")))
  expect_true(grepl(">Size<", out$page.content, fixed = TRUE))
  expect_true(grepl(">Power<", out$knitr, fixed = TRUE))

  expect_warning(tab_fa(fit, factor.labels = "x"), "factor.labels")
})
