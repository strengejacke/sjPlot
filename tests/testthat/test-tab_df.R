test_that("tab_df keeps column names that are not syntactic", {
  dat <- data.frame(1, 2.5, check.names = FALSE)
  names(dat) <- c("x+y", "a b")
  tab <- tab_df(dat)

  expect_match(tab$page.content, ">x+y</th>", fixed = TRUE)
  expect_match(tab$page.content, ">a b</th>", fixed = TRUE)
})
