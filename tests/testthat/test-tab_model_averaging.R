test_that("tab_model shows the full or conditional average of MuMIn models", {
  skip_if_not_installed("MuMIn")
  set.seed(1)
  d <- data.frame(y = rpois(60, 3), a = factor(rep(c("C", "AP"), 30)), b = rnorm(60))
  m1 <- glm(y ~ a, family = poisson, data = d)
  m2 <- glm(y ~ b, family = poisson, data = d)
  avg <- suppressMessages(MuMIn::model.avg(m1, m2))

  est <- function(...) {
    out <- suppressMessages(tab_model(avg, transform = NULL, show.r2 = FALSE, file = tempfile(fileext = ".html"), ...))
    k <- gsub("&#45;", "", out$knitr, fixed = TRUE)
    as.numeric(regmatches(k, gregexpr("(?<=>)[0-9]+[.][0-9]{2}(?=</td>)", k, perl = TRUE))[[1]])
  }
  cond <- est()
  full <- est(avg.component = "full")
  expect_false(isTRUE(all.equal(cond, full)))

  expected_full <- unname(abs(round(MuMIn::coefTable(avg, full = TRUE)[, 1], 2)))
  expected_cond <- unname(abs(round(MuMIn::coefTable(avg, full = FALSE)[, 1], 2)))
  expect_true(all(expected_full %in% full))
  expect_true(all(expected_cond %in% cond))
  expect_error(tab_model(avg, avg.component = "x"), "should be one of")
})
