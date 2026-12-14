test_that("sjplot selects variables without losing the grouping columns", {
  data(efc)
  grouped <- dplyr::group_by(efc[c("e42dep", "c172code", "e16sex")], e16sex)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  plots <- suppressMessages(sjplot(grouped, e42dep, c172code, fun = "grpfrq"))
  expect_length(plots, 2L)
  expect_true(all(vapply(plots, inherits, logical(1), "ggplot")))
  expect_identical(
    vapply(plots, function(plot) plot$labels$title, character(1)),
    c("elder's gender: male", "elder's gender: female")
  )

  implicit_plots <- suppressMessages(sjplot(grouped, fun = "grpfrq"))
  expect_identical(lapply(plots, "[[", "data"), lapply(implicit_plots, "[[", "data"))

  if (requireNamespace("gridExtra", quietly = TRUE)) {
    expect_s3_class(suppressMessages(plot_grid(plots)), "gtable")
  }
})

test_that("sjplot keeps explicitly selected grouping columns in plotting order", {
  data(efc)
  grouped <- dplyr::group_by(efc[c("e42dep", "c172code", "e16sex")], e16sex)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  plots <- suppressMessages(sjplot(grouped, c172code, e16sex, fun = "grpfrq"))
  expect_length(plots, 2L)

  selected <- c("c172code", "e16sex")
  subgroups <- get_grouped_data(grouped[selected], selected = selected)
  expect_identical(lapply(subgroups$data, names), rep(list(selected), 2L))
  expect_identical(
    vapply(subgroups$data, function(group) as.numeric(unique(group$e16sex)), numeric(1)),
    c(1, 2)
  )
})

test_that("sjtab uses column names as headers for unlabelled data", {
  skip_if_not_installed("dplyr")
  dat <- data.frame(
    x = rep(1:5, 4),
    y = rep(c("a", "b", "c", "d"), 5),
    f = factor(rep(1:2, 10)),
    stringsAsFactors = FALSE
  )
  tab <- sjtab(dplyr::group_by(dat, f), fun = "xtab", file = tempfile(fileext = ".html"))
  expect_false(grepl("c(1L", tab$knitr, fixed = TRUE))
  expect_true(grepl(">x</", tab$knitr, fixed = TRUE))
  expect_true(grepl(">y</", tab$knitr, fixed = TRUE))

  tab <- sjtab(dat[c("x", "y")], fun = "xtab", file = tempfile(fileext = ".html"))
  expect_false(grepl("c(1L", tab$knitr, fixed = TRUE))
  expect_true(grepl(">x</", tab$knitr, fixed = TRUE))
})

test_that("sjtab keeps variable labels and var.labels", {
  dat <- data.frame(x = rep(1:2, 4), y = rep(c("a", "b"), each = 4), stringsAsFactors = FALSE)
  dat$x <- sjlabelled::set_label(dat$x, "Label of x")
  tab <- sjtab(dat, fun = "xtab", file = tempfile(fileext = ".html"))
  expect_true(grepl("Label of x", tab$knitr, fixed = TRUE))
  tab <- sjtab(dat, fun = "xtab", var.labels = c("A", "B"), file = tempfile(fileext = ".html"))
  expect_true(grepl(">A</", tab$knitr, fixed = TRUE))
})

test_that("sjtab creates one xtab for each variable crossed with by", {
  set.seed(1)
  dat <- data.frame(
    q1 = sample.int(2, 40, TRUE),
    q2 = sample.int(3, 40, TRUE),
    q3 = sample.int(2, 40, TRUE),
    g = c("m", "f")[sample.int(2, 40, TRUE)]
  )
  tab <- sjtab(dat, fun = "xtab", by = "g", file = tempfile(fileext = ".html"))
  expect_s3_class(tab, "sjtab")
  expect_identical(lengths(regmatches(tab$knitr, gregexpr("<table", tab$knitr, fixed = TRUE))), 3L)
  for (v in c("q1", "q2", "q3")) {
    expect_true(grepl(sprintf(">%s</", v), tab$knitr, fixed = TRUE))
  }
  # Cramer's V of the 3 x 2 table (2 x 2 tables show phi), computed from the chi-squared statistic
  tbl <- table(dat$q2, dat$g)
  chi <- unname(suppressWarnings(stats::chisq.test(tbl, correct = FALSE)$statistic))
  cramer <- sqrt(chi / (sum(tbl) * (min(dim(tbl)) - 1)))
  expect_true(grepl(sprintf("Cramer's V=%.3f", cramer), tab$knitr, fixed = TRUE))
  expect_error(sjtab(dat, fun = "xtab", by = "zzz"), "must name one variable")
})
