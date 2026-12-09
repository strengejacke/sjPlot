# Labels that contain CSS class names such as "arc" (in "research") or
# "summary" must not be replaced by style definitions in the knitr output.

test_that("tab_stackfrq keeps labels that contain CSS class names", {
  set.seed(1)
  d <- data.frame(
    a = sample.int(4, 50, TRUE),
    b = sample.int(4, 50, TRUE)
  )
  tab <- tab_stackfrq(d, var.labels = c("research", "search arc"), alternate.rows = TRUE)
  expect_match(tab$knitr, ">research</td>", fixed = TRUE)
  expect_match(tab$knitr, ">search arc</td>", fixed = TRUE)
  expect_match(tab$knitr, "background-color:#eaeaea;", fixed = TRUE)
})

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

test_that("tab_corr and tab_xtab keep labels that contain CSS class names", {
  corr <- tab_corr(mtcars[c("mpg", "wt")], var.labels = c("summary score", "Hothead"))
  expect_match(corr$knitr, ">summary score</td>", fixed = TRUE)
  expect_match(corr$knitr, ">Hothead</td>", fixed = TRUE)
  expect_false(grepl("tdata", corr$knitr, fixed = TRUE))

  x <- factor(c("summary", "detail", "summary", "detail"))
  y <- factor(c("a", "b", "b", "a"))
  xtab <- tab_xtab(x, y, var.labels = c("Course summary", "Group"))
  expect_match(xtab$knitr, ">summary</td>", fixed = TRUE)
  expect_match(xtab$knitr, "Course summary", fixed = TRUE)
  expect_false(grepl("tdata", xtab$knitr, fixed = TRUE))
})
