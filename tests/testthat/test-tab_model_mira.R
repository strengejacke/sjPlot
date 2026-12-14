test_that("tab_model pools mira objects with mice::pool()", {
  skip_if_not_installed("mice")
  set.seed(123)
  imp <- suppressWarnings(mice::mice(mice::nhanes, m = 3, print = FALSE))
  fit <- with(imp, lm(age ~ bmi + chl))
  pooled <- do.call(mice::pool, list(fit))

  tab <- tab_model(fit, use.viewer = FALSE)
  expect_length(tab$knitr, 1)
  expect_identical(lengths(regmatches(tab$knitr, gregexpr("<table", tab$knitr, fixed = TRUE))), 1L)

  # same estimates and confidence intervals as the pooled model; tab_model()
  # prints negative values with the HTML entity of minus.sign
  fmt <- function(x) gsub("-", "&#45;", sprintf("%.2f", x), fixed = TRUE)
  sm <- summary(pooled, conf.int = TRUE)
  ci <- unlist(sm[1, c("conf.low", "conf.high")])
  expect_true(grepl(sprintf("%s&nbsp;&ndash;&nbsp;%s", fmt(ci[[1]]), fmt(ci[[2]])), tab$knitr, fixed = TRUE))
  expect_true(grepl(fmt(sm$estimate[1]), tab$knitr, fixed = TRUE))
  tab_pooled <- tab_model(pooled, use.viewer = FALSE)
  expect_identical(
    gsub("[[:space:]]+", " ", tab$page.content),
    gsub("[[:space:]]+", " ", tab_pooled$page.content)
  )

  # mira and other models can be mixed
  m <- lm(age ~ bmi + chl, data = mice::nhanes)
  tab2 <- tab_model(fit, m, use.viewer = FALSE)
  expect_identical(lengths(regmatches(tab2$knitr, gregexpr("<table", tab2$knitr, fixed = TRUE))), 1L)
})
