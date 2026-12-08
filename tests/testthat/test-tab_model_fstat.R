test_that("tab_model prints the F-statistic of linear models", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + hp, data = mtcars)

  tab <- tab_model(m1, m2, show.fstat = TRUE)
  expect_match(tab$page.content, ">F-statistic</td>", fixed = TRUE)
  expect_match(tab$page.content, ">91.375 (df = 1, 30)</td>", fixed = TRUE)
  expect_match(tab$page.content, ">69.211 (df = 2, 29)</td>", fixed = TRUE)

  expect_no_match(tab_model(m1)$page.content, "F-statistic", fixed = TRUE)
})
