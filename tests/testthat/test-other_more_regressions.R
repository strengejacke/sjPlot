cell_text <- function(html) {
  x <- gsub("<[^>]+>", "|", html)
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- gsub("&#37;", "%", x, fixed = TRUE)
  x <- gsub(" %", "%", x, fixed = TRUE)
  x <- gsub("\\s+", " ", x)
  x <- gsub("\\|[ |]*\\|", "|", x)
  trimws(x, whitespace = "[ |]")
}

test_that("tab_xtab(show.row.prc = TRUE) shows N and row percentages side by side (#360)", {
  set.seed(1)
  d <- data.frame(
    period = factor(sample(c("old", "young"), 300, TRUE, c(0.1, 0.9))),
    sex = factor(sample(c("f", "m"), 300, TRUE))
  )
  tb <- tab_xtab(d$period, d$sex, show.row.prc = TRUE)
  rows <- strsplit(tb$page.content, "</tr>", fixed = TRUE)[[1]]
  tab <- table(d$period, d$sex)
  prc <- prop.table(tab, 1) * 100
  for (lev in c("old", "young")) {
    hit <- rows[grepl(paste0(">", lev, "</td>"), rows, fixed = TRUE)]
    txt <- cell_text(hit)
    expected <- paste(
      lev,
      tab[lev, "f"], paste0(format(round(prc[lev, "f"], 1), nsmall = 0), "%"),
      tab[lev, "m"], paste0(format(round(prc[lev, "m"], 1), nsmall = 0), "%"),
      sum(tab[lev, ]), "100%",
      sep = "|"
    )
    expect_identical(txt, expected)
  }
})

test_that("plot_xtab(bar.pos = 'stack', margin = 'row'): labels sit in the middle of their segments (#593)", {
  set.seed(1)
  d <- data.frame(
    g = factor(sample(c("a", "b", "c"), 300, TRUE)),
    period = factor(sample(c("old", "young"), 300, TRUE, c(0.1, 0.9)))
  )
  tab <- prop.table(table(d$g, d$period), 1)
  for (flip in c(FALSE, TRUE)) {
    p <- plot_xtab(d$g, d$period, margin = "row", bar.pos = "stack", show.n = FALSE, coord.flip = flip)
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
})

test_that("tab_itemscale() returns HTML for R Markdown and writes a file (#658)", {
  df <- data.frame(a = c(1, 2, 3, 4, 2, 3), b = c(2, 2, 3, 4, 1, 3), c = c(1, 3, 3, 4, 2, 2))
  tb <- suppressMessages(tab_itemscale(df))
  expect_type(tb$knitr, "character")
  expect_match(tb$knitr, "<table", fixed = TRUE)
  expect_match(tb$knitr, ">c</td>", fixed = TRUE)
  expect_false("no.output" %in% names(formals(tab_itemscale)))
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

test_that("plot_frq() uses the OutDec separator in 'n (p%)' labels (#436)", {
  old <- options(OutDec = ",")
  on.exit(options(old))
  p <- plot_frq(factor(datasets::mtcars$vs), show.prc = TRUE, show.n = TRUE)
  lbl <- unlist(lapply(ggplot2::ggplot_build(p)$data, function(d) as.character(d$label)))
  expect_true("18\n(56,2%)" %in% lbl)
  expect_true("14\n(43,8%)" %in% lbl)
})
