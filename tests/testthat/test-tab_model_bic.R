test_that("tab_model prints the BIC of each model", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::glm(am ~ wt, data = mtcars, family = binomial())

  tab <- tab_model(m1, m2, show.bic = TRUE)
  expect_match(tab$page.content, ">BIC</td>", fixed = TRUE)
  expect_match(tab$page.content, sprintf(">%.3f</td>", stats::BIC(m1)), fixed = TRUE)
  expect_match(tab$page.content, sprintf(">%.3f</td>", stats::BIC(m2)), fixed = TRUE)

  expect_no_match(tab_model(m1)$page.content, ">BIC</td>", fixed = TRUE)
})
