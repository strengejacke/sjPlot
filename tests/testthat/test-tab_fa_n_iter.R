test_that("tab_fa accepts psych::fa() results with n.iter > 1", {
  skip_if_not_installed("psych")

  dat <- stats::na.omit(psych::bfi[, 1:10])
  set.seed(1)
  fa_ci <- psych::fa(dat, nfactors = 2, rotate = "varimax", n.iter = 5)
  fa_single <- psych::fa(dat, nfactors = 2, rotate = "varimax")
  expect_s3_class(fa_ci, "fa.ci")

  for (sort in c(TRUE, FALSE)) {
    expect_identical(
      suppressMessages(tab_fa(fa_ci, sort = sort))$page.content,
      suppressMessages(tab_fa(fa_single, sort = sort))$page.content
    )
  }
})

test_that("tab_fa gives an informative error for unsupported input", {
  skip_if_not_installed("psych")

  expect_error(tab_fa(as.matrix(mtcars)), "must be a data frame", fixed = TRUE)
})
