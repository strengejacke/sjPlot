test_that("show.reflvl adds reference levels to coefficient plots", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$gear <- factor(d$gear)
  m <- lm(mpg ~ cyl + gear + wt, data = d)

  p0 <- plot_model(m)
  expect_identical(nrow(p0$data), 5L)

  p <- plot_model(m, show.reflvl = TRUE)
  expect_identical(nrow(p$data), 7L)
  ref <- p$data[p$data$term %in% c("cyl4", "gear3"), ]
  expect_identical(nrow(ref), 2L)
  expect_true(all(ref$estimate == 0))
  expect_true(all(is.na(ref$conf.low)))
  # reference level is shown next to the other levels of its variable
  terms <- as.character(p$data$term)
  expect_identical(
    terms[order(match(terms, rev(levels(p$data$term))))],
    c("cyl4", "cyl6", "cyl8", "gear3", "gear4", "gear5", "wt")
  )
  # estimates of the other terms are unchanged
  keep <- p$data[!p$data$term %in% c("cyl4", "gear3"), ]
  expect_equal(keep$estimate[match(p0$data$term, keep$term)], p0$data$estimate)
})

test_that("show.reflvl uses 1 for exponentiated estimates", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m <- glm(am ~ cyl + wt, data = d, family = binomial)
  p <- suppressWarnings(plot_model(m, show.reflvl = TRUE))
  expect_identical(p$data$estimate[p$data$term == "cyl4"], 1)
})

test_that("show.reflvl keeps the confidence intervals of the other terms", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$gear <- factor(d$gear)
  m <- lm(mpg ~ cyl + gear + wt, data = d)
  ci <- suppressWarnings(plot_model(m)$data)

  p <- plot_model(m, show.reflvl = TRUE)
  b <- ggplot2::ggplot_build(p)
  err <- b$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1)))[1]]]
  # one bar per coefficient, none with missing limits
  expect_identical(sum(!is.na(err$ymin) & !is.na(err$ymax)), 5L)
  # the axis covers all confidence intervals
  rng <- b$layout$panel_scales_y[[1]]$get_limits()
  expect_lte(rng[1], min(ci$conf.low))
  expect_gte(rng[2], max(ci$conf.high))
})

test_that("show.reflvl draws reference levels in a neutral color", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m <- lm(mpg ~ cyl + wt, data = d)
  p <- plot_model(m, show.reflvl = TRUE)
  expect_identical(as.character(p$data$group[p$data$term == "cyl4"]), "reference")
  col <- ggplot2::ggplot_build(p)$data[[1]]
  pts <- col[col$x == which(levels(p$data$term) == "cyl4"), ]
  expect_true(all(pts$colour == "grey60"))
})
