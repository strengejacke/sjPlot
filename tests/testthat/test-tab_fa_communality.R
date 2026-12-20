test_that("tab_fa matches communalities to sorted items", {
  skip_if_not_installed("psych")
  skip_if_not_installed("GPArotation")

  dat <- stats::na.omit(psych::bfi[, 1:25])
  comm <- function(sort) {
    out <- suppressMessages(tab_fa(dat, nmbr.fctr = 5, sort = sort, show.comm = TRUE))$page.content
    n1 <- regmatches(out, regexpr(">N1</td>(?s:.*?)</tr>", out, perl = TRUE))
    regmatches(n1, regexpr("[0-9.]+(?=</td>[[:space:]]*</tr>)", n1, perl = TRUE))
  }

  expect_length(comm(FALSE), 1)
  expect_identical(comm(TRUE), comm(FALSE))
})

test_that("tab_fa shows item communalities for principal axis factoring (#794)", {
  skip_if_not_installed("psych")

  dat <- stats::na.omit(psych::bfi[, 1:10])
  out <- suppressMessages(
    tab_fa(dat, method = "pa", rotation = "varimax", nmbr.fctr = 2, show.comm = TRUE)
  )$page.content
  fa <- psych::fa(dat, nfactors = 2, fm = "pa", rotate = "varimax")
  comm_cells <- "(?<=class=\"tdata comm centeralign)[^\"]*\">[0-9.]+"
  shown <- regmatches(out, gregexpr(comm_cells, out, perl = TRUE))[[1]]
  h2 <- rowSums(unclass(fa$loadings)^2)
  expect_identical(sub(".*>", "", shown), sprintf("%.2f", h2))
  total <- sprintf("(?s)Total Communalities</td>.*?>%.2f</td>", sum(h2))
  expect_match(out, total, perl = TRUE)
})
