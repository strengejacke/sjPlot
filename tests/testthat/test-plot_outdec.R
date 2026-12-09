labels_of <- function(p) {
  unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) {
    if ("label" %in% names(d)) as.character(d$label)
  }))
}

test_that("plot_frq respects options(OutDec)", {
  old <- options(OutDec = ",")
  on.exit(options(old))
  p <- plot_frq(mtcars$vs, show.prc = TRUE, show.n = TRUE)
  lbl <- labels_of(p)
  expect_true(any(grepl("[0-9],[0-9]%", lbl)))
  expect_false(any(grepl("[0-9][.][0-9]%", lbl)))
  p <- plot_frq(mtcars$mpg, type = "histogram", show.mean = TRUE)
  expect_true(any(grepl("20,1", labels_of(p), fixed = TRUE)))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(print(p))
  options(OutDec = ".")
  lbl <- labels_of(plot_frq(mtcars$vs, show.prc = TRUE, show.n = TRUE))
  expect_true(any(grepl("[0-9][.][0-9]%", lbl)))
})

test_that("plot_stackfrq and plot_likert respect options(OutDec)", {
  old <- options(OutDec = ",")
  on.exit(options(old))
  d <- data.frame(a = c(1, 2, 3, 4, 2, 1, 2), b = c(3, 4, 2, 1, 1, 2, 3), c = c(1, 2, 3, 4, 2, 1, 3))
  lbl <- labels_of(plot_stackfrq(d))
  expect_true(any(grepl("[0-9],[0-9]%", lbl)))
  expect_false(any(grepl("[.]", lbl)))
  lbl <- labels_of(plot_likert(d, values = "show", digits = 1))
  expect_true(any(grepl("[0-9],[0-9]", lbl)))
  expect_false(any(grepl("[.]", lbl)))
})
