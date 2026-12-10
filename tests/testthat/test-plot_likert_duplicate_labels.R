test_that("plot_likert works with duplicated value labels", {
  skip_if_not_installed("sjlabelled")
  skip_if_not_installed("ggrepel")

  set.seed(1)
  items <- data.frame(
    a = sample(1:4, 100, replace = TRUE),
    b = sample(1:4, 100, replace = TRUE),
    c = sample(1:4, 100, replace = TRUE)
  )
  items[] <- lapply(items, sjlabelled::set_labels, labels = c("x", "x", "y", "z"))

  p <- plot_likert(items)
  expect_s3_class(p, "ggplot")
  fill_labels <- ggplot2::ggplot_build(p)$plot$scales$get_scales("fill")$get_labels()
  expect_identical(as.character(fill_labels), c("x", "x", "y", "z"))
})
