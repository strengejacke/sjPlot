test_that("tab_xtab can omit the total row and column", {
  skip_if_not_installed("sjstats")
  tab <- table(mtcars$cyl, mtcars$gear)
  count_cells <- function(html) {
    lengths(regmatches(html, gregexpr("class=\"td_n\"", html, fixed = TRUE)))
  }

  out <- suppressWarnings(tab_xtab(mtcars$cyl, mtcars$gear, show.summary = FALSE))
  expect_true(grepl("Total", out$page.content, fixed = TRUE))
  expect_identical(count_cells(out$page.content), 16L)

  out <- suppressWarnings(tab_xtab(mtcars$cyl, mtcars$gear, show.total = FALSE, show.summary = FALSE))
  expect_false(grepl("Total", out$page.content, fixed = TRUE))
  expect_false(grepl("totcol", out$page.content, fixed = TRUE))
  expect_identical(count_cells(out$page.content), as.integer(length(tab)))
  # the last data row closes the table
  expect_true(grepl("lasttablerow", out$page.content, fixed = TRUE))
  for (i in as.vector(tab)) {
    expect_true(grepl(sprintf(">%i<", i), out$page.content, fixed = TRUE))
  }

  # the summary row spans only the printed columns
  out <- suppressWarnings(tab_xtab(mtcars$cyl, mtcars$gear, show.total = FALSE))
  expect_true(grepl("colspan=\"4\">&chi;", out$page.content, fixed = TRUE))
  expect_false(grepl("Total", out$knitr, fixed = TRUE))
})
