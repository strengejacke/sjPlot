# Helper: text of all HTML table cells, with entities replaced by plain text.
table_cells <- function(tab) {
  x <- tab$page.content
  x <- gsub("<[^>]*>", "\n", x)
  x <- trimws(strsplit(x, "\n", fixed = TRUE)[[1]])
  x[nzchar(x)]
}

test_that("plot_likert() assigns the palette in category order for 10 categories (#274)", {
  skip_if_not_installed("ggrepel")
  # distinct frequencies identify the category of each bar segment
  counts <- 4 + 2 * (1:10)
  d <- data.frame(q = rep(1:10, times = counts))
  built <- ggplot2::ggplot_build(plot_likert(d))
  bars <- Filter(function(l) all(c("fill", "ymin", "ymax") %in% names(l)), built$data)
  segments <- do.call(rbind, lapply(bars, function(l) l[, c("fill", "ymin", "ymax")]))
  segments$share <- segments$ymax - segments$ymin
  segments <- segments[order(abs(segments$share)), ]
  expect_identical(nrow(segments), 10L)
  # category 1 is the smallest share, category 10 the largest
  expect_equal(abs(segments$share), counts / sum(counts), tolerance = 1e-3)
  expect_identical(
    segments$fill,
    c(
      "#543005", "#8C510A", "#BF812D", "#DFC27D", "#F6E8C3",
      "#C7EAE5", "#80CDC1", "#35978F", "#01665E", "#003C30"
    )
  )
})

test_that("plot_likert(legend.labels) shows the supplied labels (#773)", {
  skip_if_not_installed("ggrepel")
  set.seed(2)
  d <- data.frame(q1 = sample.int(4, 100, TRUE), q2 = sample.int(4, 100, TRUE))
  labs <- c("Strongly Disagree", "Disagree", "Agree", "Strongly Agree")
  p <- plot_likert(d, legend.labels = labs)
  fill_scale <- ggplot2::ggplot_build(p)$plot$scales$get_scales("fill")
  expect_identical(as.character(fill_scale$get_labels()), labs)
  expect_false(anyNA(fill_scale$get_labels()))
})

test_that("plot_likert label size follows set_theme(geom.label.size) (#831)", {
  skip_if_not_installed("ggrepel")
  # set_theme() changes the default aesthetics of many geoms: restore all of them
  geom_names <- c(
    "Abline", "Area", "Bar", "Boxplot", "Density", "Dotplot", "Errorbar",
    "Errorbarh", "Hline", "Line", "Point", "Text", "Tile"
  )
  geoms <- mget(paste0("Geom", geom_names), asNamespace("ggplot2"))
  if (!inherits(ggplot2::GeomCol, "GeomBar")) {
    geoms$col <- ggplot2::GeomCol
  }
  defaults <- lapply(geoms, function(geom) get0("default_aes", geom, inherits = FALSE))
  theme <- ggplot2::theme_get()
  on.exit({
    for (i in seq_along(geoms)) {
      geom <- geoms[[i]]
      if (is.null(defaults[[i]])) {
        if (exists("default_aes", geom, inherits = FALSE)) {
          rm(list = "default_aes", envir = geom)
        }
      } else {
        geom$default_aes <- defaults[[i]]
      }
    }
    ggplot2::theme_set(theme)
  }, add = TRUE)

  d <- data.frame(agreement = rep(1:5, each = 2))
  for (size in c(2, 6)) {
    set_theme(geom.label.size = size)
    layers <- ggplot2::ggplot_build(plot_likert(d, cat.neutral = 3, values = "show"))$data
    labels <- Filter(function(l) "label" %in% names(l), layers)
    expect_gt(length(labels), 0)
    expect_true(all(vapply(labels, function(l) all(l$size == size), logical(1))))
  }
})

test_that("tab_itemscale shows the item names (#813)", {
  set.seed(3)
  d <- data.frame(
    item_a = sample.int(4, 50, TRUE),
    item_b = sample.int(4, 50, TRUE),
    item_c = sample.int(4, 50, TRUE),
    item_d = sample.int(4, 50, TRUE)
  )
  tab <- suppressMessages(tab_itemscale(d))
  cells <- table_cells(tab)
  expect_true(all(names(d) %in% cells))
  # item names are the first column of each row
  expect_identical(cells[cells %in% names(d)], names(d))
})

test_that("sjt.xtab() runs without warning and shows the test statistics (#781)", {
  d <- data.frame(
    colA = c("M", "H", "H", "M", "H", "M"),
    colB = c("N", "N", "N", "B", "B", "B"),
    stringsAsFactors = FALSE
  )
  expect_no_warning(sjt.xtab(d$colA, d$colB))
  tab <- suppressWarnings(sjt.xtab(d$colA, d$colB))
  expect_match(tab$page.content, "df=1", fixed = TRUE)
  expect_match(tab$page.content, "Fisher's p=", fixed = TRUE)
})

test_that("HTML tables keep non-ASCII labels intact (#856, #648)", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))

  polish <- c("zaj\u0119cie", "p\u0142e\u0107")
  x <- factor(c(polish, polish))
  y <- factor(c("a", "a", "b", "b"))
  tab <- tab_xtab(x, y)
  expect_match(tab$header, "charset=UTF-8", fixed = TRUE)
  expect_true(all(vapply(polish, grepl, logical(1), x = tab$page.content, fixed = TRUE)))

  chinese <- data.frame(a = 1:2, b = 3:4)
  names(chinese) <- c("\u4e00", "\u4e8c")
  tab <- tab_df(chinese)
  expect_match(tab$page.complete, "charset=UTF-8", fixed = TRUE)
  expect_true(all(names(chinese) %in% table_cells(tab)))
})
