test_that("aic.original.scale switches between corrected and plain AIC", {
  m <- lm(log(mpg) ~ log(wt), data = mtcars)
  html_aic <- function(...) {
    suppressMessages(tab_model(m, show.aic = TRUE, show.aicc = TRUE, ...)$page.content)
  }
  corrected <- sprintf("%.3f", performance::performance_aic(m))
  plain <- sprintf("%.3f", stats::AIC(m))
  expect_false(identical(corrected, plain))
  expect_true(grepl(corrected, html_aic(), fixed = TRUE))
  expect_false(grepl(plain, html_aic(), fixed = TRUE))
  html <- html_aic(aic.original.scale = FALSE)
  expect_true(grepl(plain, html, fixed = TRUE))
  expect_false(grepl(corrected, html, fixed = TRUE))
  # AICc is AIC + 2k(k + 1) / (n - k - 1), with k = 3 estimated parameters
  expect_true(grepl(sprintf("%.3f", stats::AIC(m) + 24 / (32 - 3 - 1)), html, fixed = TRUE))
})

test_that("aic.original.scale = FALSE reports stats::AIC() of REML gls fits", {
  skip_if_not_installed("nlme")
  m <- nlme::gls(mpg ~ wt, data = mtcars)
  html_aic <- function(...) {
    suppressMessages(tab_model(m, show.aic = TRUE, ...)$page.content)
  }
  expect_true(grepl(sprintf("%.3f", stats::AIC(m)), html_aic(aic.original.scale = FALSE), fixed = TRUE))
  expect_true(grepl(sprintf("%.3f", performance::performance_aic(m)), html_aic(), fixed = TRUE))
})
