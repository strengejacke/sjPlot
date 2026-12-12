test_that("tab_model shows a p-value column for standardized estimates", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  cells <- function(x) regmatches(x, gregexpr(">[^<>]+</t[dh]>", x))[[1]]

  # the standardized intercept is zero, so its p-value is 1
  tab <- tab_model(m, show.std = TRUE, show.est = TRUE)
  expect_true(">std. p</td>" %in% cells(tab$knitr))
  p_std <- summary(lm(mpg ~ wt + hp, data = as.data.frame(scale(mtcars))))$coefficients[, 4]
  expect_equal(round(unname(p_std[1]), 3), 1)
  expect_true(">1.000</td>" %in% cells(tab$knitr))

  # no intercept shown: p-values and statistics are identical, no extra column
  tab <- tab_model(m, show.std = TRUE, show.est = TRUE, show.intercept = FALSE)
  expect_false(">std. p</td>" %in% cells(tab$knitr))
})
