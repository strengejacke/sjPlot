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

test_that("sjplot weight.by can refer to a column of the piped data", {
  data(efc)
  d <- efc[c("e42dep", "c172code", "e16sex", "e17age")]
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  reference <- plot_xtab(d$e42dep, d$c172code, weight.by = d$e17age)
  p <- suppressMessages(sjplot(d[c("e42dep", "c172code", "e17age")], e42dep, c172code, weight.by = e17age, fun = "xtab"))
  expect_equal(p$data, reference$data)
  p <- suppressMessages(sjplot(d, e42dep, c172code, weight.by = "e17age", fun = "xtab"))
  expect_equal(p$data, reference$data)
  p <- suppressMessages(sjplot(d, e42dep, c172code, weight.by = d$e17age, fun = "xtab"))
  expect_equal(p$data, reference$data)

  # grouped data: weights are split along with the data
  grouped <- dplyr::group_by(d, e16sex)
  plots <- suppressMessages(
    sjplot(grouped, e42dep, c172code, weight.by = e17age, fun = "xtab")
  )
  expect_length(plots, 2L)
  for (i in 1:2) {
    sub <- d[d$e16sex == i, ]
    expected <- plot_xtab(sub$e42dep, sub$c172code, weight.by = sub$e17age)
    expect_equal(plots[[i]]$data[c("prc", "n")], expected$data[c("prc", "n")], ignore_attr = TRUE)
    # weighted counts differ from unweighted counts
    unweighted <- plot_xtab(sub$e42dep, sub$c172code)
    expect_false(isTRUE(all.equal(plots[[i]]$data$n, unweighted$data$n)))
  }
  plots_vec <- suppressMessages(
    sjplot(grouped, e42dep, c172code, weight.by = d$e17age, fun = "xtab")
  )
  expect_equal(lapply(plots_vec, "[[", "data"), lapply(plots, "[[", "data"))
})
