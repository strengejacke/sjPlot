test_that("tab_xtab() prints the phi entity with a semicolon", {
  skip_if_not_installed("sjstats")
  d <- data.frame(
    a = c(1, 1, 1, 2, 2, 2, 1, 2, 1, 2),
    b = c(1, 1, 2, 2, 2, 1, 1, 2, 1, 2)
  )
  out <- tab_xtab(d$a, d$b, show.summary = TRUE)
  expect_match(out$knitr, "&phi;=", fixed = TRUE)
  expect_false(grepl("&phi=", out$knitr, fixed = TRUE))
})
