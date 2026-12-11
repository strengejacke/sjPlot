test_that("tab_model can report residual standard errors for linear models", {
  simple <- stats::lm(mpg ~ wt, data = mtcars)
  weighted <- stats::lm(mpg ~ wt + hp, data = mtcars, weights = cyl)
  binomial <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())

  expect_no_match(tab_model(simple)$page.content, "Residual standard error", fixed = TRUE)
  tab <- tab_model(simple, weighted, binomial, show.rse = TRUE)
  rows <- strsplit(tab$page.content, "<tr>", fixed = TRUE)[[1]]
  residual_row <- grep(">Residual standard error</td>", rows, fixed = TRUE, value = TRUE)
  expect_length(residual_row, 1L)
  cells <- regmatches(residual_row, gregexpr("(?<=>)[^<>]+(?=</td>)", residual_row, perl = TRUE))[[1]]
  expect_identical(
    cells,
    c("Residual standard error", sprintf("%.3f", stats::sigma(simple)),
      sprintf("%.3f", stats::sigma(weighted)), "&nbsp;")
  )

  expect_no_match(tab_model(binomial, show.rse = TRUE)$page.content, "Residual standard error", fixed = TRUE)
})
