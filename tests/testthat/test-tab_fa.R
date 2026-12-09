test_that("tab_fa reports the same Cronbach's alpha with and without sorting", {
  skip_if_not_installed("psych")
  skip_if_not_installed("GPArotation")

  dat <- stats::na.omit(psych::bfi[, 1:25])
  alphas <- function(sort) {
    out <- suppressMessages(tab_fa(dat, nmbr.fctr = 5, sort = sort))$page.content
    regmatches(out, gregexpr("cronbach\">-?[0-9.]+</td>", out))[[1]]
  }

  expect_length(alphas(FALSE), 5)
  expect_identical(alphas(TRUE), alphas(FALSE))
})
