test_that("tab_fa and tab_pca keep labels that contain CSS class names", {
  skip_if_not_installed("psych")
  skip_if_not_installed("GPArotation")

  dat <- stats::na.omit(psych::bfi[, 1:10])
  labs <- paste0("Research ", seq_len(10))

  fa <- suppressMessages(tab_fa(dat, nmbr.fctr = 2, var.labels = labs))
  expect_match(fa$knitr, ">Research 1</td>", fixed = TRUE)

  pca <- suppressMessages(tab_pca(dat, nmbr.fctr = 2, var.labels = labs))
  expect_match(pca$knitr, ">Research 1</td>", fixed = TRUE)
})
