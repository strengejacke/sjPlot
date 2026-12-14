test_that("tab_fa works with a one-factor solution", {
  skip_if_not_installed("psych")

  dat <- stats::na.omit(psych::bfi[, 1:5])
  out <- suppressMessages(tab_fa(dat, nmbr.fctr = 1, show.comm = TRUE))
  expect_s3_class(out, "sjTable")
  expect_match(out$page.content, "Factor 1", fixed = TRUE)
  expect_false(grepl("Factor 2", out$page.content, fixed = TRUE))
})
