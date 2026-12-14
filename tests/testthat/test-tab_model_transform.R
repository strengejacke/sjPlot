test_that("tab_model accepts one transformation per model", {
  m <- glm(am ~ wt, data = mtcars, family = binomial)
  cells <- function(tf) {
    out <- suppressWarnings(tab_model(m, m, transform = tf, show.ci = FALSE, file = tempfile(fileext = ".html")))
    k <- gsub("&#45;", "-", out$knitr, fixed = TRUE)
    as.numeric(regmatches(k, gregexpr("(?<=>)-?[0-9]+[.][0-9]{2}(?=</td>)", k, perl = TRUE))[[1]])
  }
  est <- unname(stats::coef(m))
  both <- cells(list("exp", NULL))
  expect_true(all(round(exp(est), 2) %in% both))
  expect_true(all(round(est, 2) %in% both))
  expect_identical(cells(c("exp", "identity")), both)
  expect_error(
    tab_model(m, m, transform = list("exp", NULL, "exp"), file = tempfile(fileext = ".html")),
    "one element per model"
  )
})
