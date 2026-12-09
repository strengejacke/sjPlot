test_that("default HTML encoding is UTF-8 in a UTF-8 session", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))

  x <- factor(c("zaj\u0119cie", "p\u0142e\u0107", "zaj\u0119cie", "p\u0142e\u0107"))
  y <- factor(c("a", "a", "b", "b"))
  tab <- tab_xtab(x, y)
  expect_match(tab$header, "charset=UTF-8", fixed = TRUE)
})
