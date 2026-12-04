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
