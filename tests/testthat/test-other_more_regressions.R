test_that("plot_xtab(bar.pos = 'stack', margin = 'row'): labels sit in the middle of their segments (#593)", {
  set.seed(1)
  d <- data.frame(
    g = factor(sample(c("a", "b", "c"), 300, TRUE)),
    period = factor(sample(c("young", "old"), 300, TRUE, c(0.9, 0.1)), levels = c("young", "old"))
  )
  tab <- prop.table(table(d$g, d$period), 1)
  for (flip in c(FALSE, TRUE)) {
    p <- plot_xtab(d$g, d$period, margin = "row", bar.pos = "stack", show.n = FALSE, coord.flip = flip)
    expect_identical(levels(p$data$group), c("young", "old"))
    built <- ggplot2::ggplot_build(p)$data
    bars <- built[[1]]
    labels <- built[[2]]
    expect_equal(labels$y, (bars$ymin + bars$ymax) / 2, tolerance = 1e-3)
    height <- bars$ymax - bars$ymin
    expect_equal(height, tab[cbind(bars$x, (bars$group - 1) %% 2 + 1)], tolerance = 1e-3, ignore_attr = TRUE)
    shown <- as.numeric(sub("%", "", labels$label, fixed = TRUE))
    expect_lt(max(abs(shown - height * 100)), 0.11)
  }
})

test_that("plot_xtab(margin = 'row', bar.pos = 'stack') gives bars of 100% per group (#863)", {
  set.seed(2)
  d <- data.frame(g = factor(sample(c("a", "b", "c"), 200, TRUE)), h = factor(sample(c("x", "y", "z"), 200, TRUE)))
  p <- plot_xtab(d$g, d$h, margin = "row", bar.pos = "stack", show.n = FALSE)
  bars <- ggplot2::ggplot_build(p)$data[[1]]
  top <- tapply(bars$ymax, bars$x, max)
  expect_equal(as.vector(top), rep(1, 3), tolerance = 1e-3)
  expect_equal(as.vector(tapply(bars$ymax - bars$ymin, bars$x, sum)), rep(1, 3), tolerance = 1e-3)
  # two grouping variables crossed with interaction(): one bar of 100% per combination
  d$k <- factor(sample(c("k1", "k2"), 200, TRUE))
  p2 <- plot_xtab(interaction(d$g, d$k), d$h, margin = "row", bar.pos = "stack", show.n = FALSE)
  bars2 <- ggplot2::ggplot_build(p2)$data[[1]]
  expect_length(unique(bars2$x), 6)
  expect_equal(as.vector(tapply(bars2$ymax - bars2$ymin, bars2$x, sum)), rep(1, 6), tolerance = 1e-3)
})

test_that("tab_itemscale() returns HTML for R Markdown and writes a file (#658)", {
  df <- data.frame(a = c(1, 2, 3, 4, 2, 3), b = c(2, 2, 3, 4, 1, 3), c = c(1, 3, 3, 4, 2, 2))
  tb <- suppressMessages(tab_itemscale(df))
  expect_type(tb$knitr, "character")
  expect_match(tb$knitr, "<table", fixed = TRUE)
  expect_match(tb$knitr, ">c</td>", fixed = TRUE)
  kp <- knitr::knit_print(tb)
  expect_s3_class(kp, "knit_asis")
  expect_match(as.character(kp), "<table", fixed = TRUE)
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f))
  utils::capture.output(print(suppressMessages(tab_itemscale(df, file = f))))
  expect_true(file.exists(f))
  expect_match(paste(readLines(f, warn = FALSE), collapse = "\n"), "<table", fixed = TRUE)
})

test_that("frequency tables keep non-ASCII labels and declare UTF-8 by default (#305)", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))
  x <- factor(c("zaj\u0119cie", "p\u0142e\u0107", "zaj\u0119cie", "p\u0142e\u0107", "\u017c\u00f3\u0142w"))
  tb <- tab_df(sjmisc::frq(x)[[1]])
  expect_match(tb$page.complete, "charset=UTF-8", fixed = TRUE)
  expect_match(tb$knitr, "zaj\u0119cie", fixed = TRUE)
  expect_match(tb$page.content, "\u017c\u00f3\u0142w", fixed = TRUE)
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f))
  utils::capture.output(print(tab_df(sjmisc::frq(x)[[1]], file = f)))
  txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(txt, "p\u0142e\u0107", fixed = TRUE)
})
