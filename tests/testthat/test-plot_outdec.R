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

test_that("plot_likert respects options(OutDec)", {
  old <- options(OutDec = ",")
  on.exit(options(old))
  d <- data.frame(a = c(1, 2, 3, 4, 2, 1, 2), b = c(3, 4, 2, 1, 1, 2, 3), c = c(1, 2, 3, 4, 2, 1, 3))
  lbl <- labels_of(plot_likert(d, values = "show", digits = 1))
  expect_true(any(grepl("[0-9],[0-9]", lbl)))
  expect_false(any(grepl(".", lbl, fixed = TRUE)))
})

test_that("plot_xtab, plot_grpfrq and plot_stackfrq respect options(OutDec)", {
  skip_if_not_installed("sjstats")
  old <- options(OutDec = ",")
  on.exit(options(old))
  set.seed(1)
  x <- sample(1:2, 80, replace = TRUE)
  g <- sample(1:3, 80, replace = TRUE)
  for (p in list(
    plot_xtab(x, g, show.values = TRUE, show.n = FALSE, show.prc = TRUE),
    plot_xtab(x, g, show.values = TRUE, show.n = TRUE, show.prc = TRUE),
    plot_xtab(x, g, show.values = TRUE, bar.pos = "stack"),
    plot_grpfrq(x, g, show.values = TRUE, show.prc = TRUE, show.n = TRUE),
    plot_stackfrq(data.frame(a = x, b = g), show.n = TRUE)
  )) {
    lbl <- labels_of(p)
    expect_true(any(grepl("[0-9],[0-9]%", lbl)))
    expect_false(any(grepl("[0-9][.][0-9]", lbl)))
  }
})

test_that("test statistics in plots respect options(OutDec)", {
  skip_if_not_installed("sjstats")
  skip_if_not_installed("MASS")
  old <- options(OutDec = ",")
  on.exit(options(old))
  set.seed(1)
  x <- sample(1:2, 80, replace = TRUE)
  g <- sample(1:3, 80, replace = TRUE)
  summ <- function(p) {
    unlist(lapply(p$layers, function(l) l$aes_params$label))
  }
  p <- plot_xtab(x, g, show.summary = TRUE)
  s <- summ(p)
  expect_match(s, "[0-9],[0-9][0-9]")
  expect_no_match(s, "[0-9][.][0-9]")
  p <- plot_grpfrq(x, g, show.summary = TRUE)
  s <- summ(p)
  expect_match(s, "[0-9],[0-9][0-9]")
  expect_no_match(s, "[0-9][.][0-9]")
  options(OutDec = ".")
  expect_match(summ(plot_xtab(x, g, show.summary = TRUE)), "[0-9][.][0-9][0-9]")
})

test_that("plot_model value labels respect options(OutDec)", {
  old <- options(OutDec = ",")
  on.exit(options(old))
  m <- lm(mpg ~ wt + hp, mtcars)
  lbl <- labels_of(plot_model(m, show.values = TRUE, digits = 2))
  expect_true(any(grepl("[0-9],[0-9]", lbl)))
  expect_false(any(grepl("[0-9][.][0-9]", lbl)))
  lbl <- labels_of(plot_models(m, lm(mpg ~ wt, mtcars), show.values = TRUE, digits = 2))
  expect_true(any(grepl("[0-9],[0-9]", lbl)))
  expect_false(any(grepl("[0-9][.][0-9]", lbl)))
})

test_that("dist_*, sjp.chi2 and sjp.poly respect options(OutDec)", {
  old <- options(OutDec = ",")
  on.exit(options(old))
  ann <- function(p) unlist(lapply(p$layers, function(l) l$aes_params$label))
  expect_no_match(ann(dist_norm(norm = 1.64)), "[.]")
  expect_no_match(ann(dist_t(t = 1.72, deg.f = 20)), "[.]")
  expect_no_match(ann(dist_f(f = 3.32, deg.f1 = 2, deg.f2 = 30)), "[.]")
  expect_no_match(ann(dist_chisq(chi2 = 5.99, deg.f = 2)), "[.]")
  expect_match(ann(dist_t(t = 1.72, deg.f = 20)), "t = 1,72", fixed = TRUE, all = FALSE)
  expect_match(ann(dist_chisq(chi2 = 5.99, deg.f = 2)), '"5,99"', fixed = TRUE, all = FALSE)
  options(OutDec = ".")
  expect_match(ann(dist_t(t = 1.72, deg.f = 20)), "t = 1.72", fixed = TRUE, all = FALSE)
  expect_match(ann(dist_chisq(chi2 = 5.99, deg.f = 2)), "5.99", fixed = TRUE, all = FALSE)
  options(OutDec = ",")
  set.seed(1)
  p <- sjp.chi2(data.frame(a = sample.int(3, 60, TRUE), b = sample.int(3, 60, TRUE)))
  expect_no_match(ann(p), "[0-9][.][0-9]")
  expect_match(ann(p), "[0-9],[0-9]")
  out <- capture.output(sjp.poly(mtcars$mpg, mtcars$wt, 2, show.scatter = FALSE, show.loess = FALSE))
  expect_match(out, "p(x^1): ", fixed = TRUE, all = FALSE)
  expect_no_match(grep("^p\\(", out, value = TRUE), "[0-9][.][0-9]")
})
