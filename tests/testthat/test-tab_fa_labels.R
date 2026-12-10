test_that("tab_fa keeps labels with their loadings when sorting an fa object", {
  skip_if_not_installed("psych")
  skip_if_not_installed("GPArotation")

  dat <- stats::na.omit(psych::bfi[, 1:25])
  fit <- psych::fa(dat, nfactors = 5, fm = "ml", rotate = "promax")

  # loadings shown in the table, as a list named by the row labels
  rows <- function(...) {
    out <- suppressMessages(tab_fa(fit, ...))$page.content
    tr <- regmatches(out, gregexpr("<tr>(?s:.*?)</tr>", out, perl = TRUE))[[1]]
    cells <- lapply(tr, function(x) regmatches(x, gregexpr("(?<=>)[^<>]+(?=</td>)", x, perl = TRUE))[[1]])
    cells <- Filter(length, cells)
    stats::setNames(lapply(cells, `[`, -1), vapply(cells, `[`, "", 1))
  }

  unsorted <- rows(sort = FALSE)
  expect_length(unsorted, 25)

  # default labels
  sorted <- rows(sort = TRUE)
  expect_named(sorted, rownames(psych::fa.sort(fit)$loadings))
  expect_identical(sorted[names(unsorted)], unsorted)

  # supplied labels follow the original order of the items
  labels <- paste0("item", 1:25)
  expect_identical(rows(var.labels = labels, sort = TRUE)[labels], stats::setNames(unsorted, labels))
})
