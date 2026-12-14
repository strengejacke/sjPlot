test_that("tab_model prints a single table for pooled mice models", {
  skip_if_not_installed("mice")
  set.seed(123)
  imp <- suppressWarnings(mice::mice(mice::nhanes, m = 3, print = FALSE))
  # embed the fits in the call, insight re-evaluates it to get the model info
  fit <- with(imp, lm(age ~ bmi + chl))
  pooled <- do.call(mice::pool, list(fit))

  expect_no_message(tab <- tab_model(pooled))
  expect_length(tab$knitr, 1)
  expect_equal(lengths(regmatches(tab$knitr, gregexpr("<table", tab$knitr, fixed = TRUE))), 1)
  # tab_model() prints negative values with the HTML entity of minus.sign
  fmt <- function(x) gsub("-", "&#45;", sprintf("%.2f", x), fixed = TRUE)
  est <- summary(pooled)$estimate
  sm <- summary(pooled, conf.int = TRUE)
  ci <- unlist(sm[1, c("conf.low", "conf.high")])
  expect_true(grepl(sprintf("%s&nbsp;&ndash;&nbsp;%s", fmt(ci[[1]]), fmt(ci[[2]])), tab$knitr, fixed = TRUE))
  expect_true(all(grepl(fmt(est[1]), tab$knitr, fixed = TRUE)))
  expect_match(tab$knitr, "Observations</td>[[:space:]]*<td[^>]*>25</td>")

  expect_warning(tab_model(pooled, show.std = TRUE), "tandardized estimates are not available")
})
