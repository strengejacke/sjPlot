test_that("tab_model works for pooled mice models", {
  skip_on_cran()
  skip_if_not_installed("mice")

  imp <- mice::mice(mice::nhanes2, printFlag = FALSE, seed = 1)
  m <- with(imp, stats::lm(chl ~ age + bmi))

  tab <- suppressMessages(tab_model(m))
  expect_match(tab$page.content, "bmi", fixed = TRUE)
  expect_match(tab$page.content, "Estimates", fixed = TRUE)
})
