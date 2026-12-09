test_that("tab_fa matches communalities to sorted items", {
  skip_if_not_installed("psych")
  skip_if_not_installed("GPArotation")

  dat <- stats::na.omit(psych::bfi[, 1:25])
  comm <- function(sort) {
    out <- suppressMessages(tab_fa(dat, nmbr.fctr = 5, sort = sort, show.comm = TRUE))$page.content
    row <- regmatches(out, regexpr(">N1</td>(?s:.*?)</tr>", out, perl = TRUE))
    regmatches(row, regexpr("[0-9.]+(?=</td>[[:space:]]*</tr>)", row, perl = TRUE))
  }

  expect_length(comm(FALSE), 1)
  expect_identical(comm(TRUE), comm(FALSE))
})
