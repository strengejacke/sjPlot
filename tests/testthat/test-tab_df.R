test_that("tab_df keeps column names that are not syntactic", {
  dat <- data.frame(1, 2.5, check.names = FALSE)
  names(dat) <- c("x+y", "a b")
  tab <- tab_df(dat)

  expect_match(tab$page.content, ">x+y</th>", fixed = TRUE)
  expect_match(tab$page.content, ">a b</th>", fixed = TRUE)
})

test_that("tab_df builds rows and cell classes", {
  dat <- data.frame(a = c(1.5, 2.5, 3.5), b = c("x", NA, "z"))
  tab <- tab_df(dat, alternate.rows = TRUE)
  rows <- strsplit(tab$page.content, "<tr>", fixed = TRUE)[[1]]
  expect_length(rows, 5)
  expect_match(rows[4], "tdata centeralign arc col2\">NA</td>", fixed = TRUE)
  expect_match(rows[5], "tdata firsttablecol lasttablerow col1\">3.50</td>", fixed = TRUE)
  expect_false(grepl("arc", rows[3], fixed = TRUE))
})
