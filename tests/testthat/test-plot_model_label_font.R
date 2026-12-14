test_that("value labels in plot_model() follow the font family of theme_sjplot()", {
  m <- stats::lm(mpg ~ wt + hp, data = mtcars)
  p <- plot_model(m, show.values = TRUE) + theme_sjplot(base_family = "serif")
  b <- ggplot2::ggplot_build(p)
  is_text <- vapply(p$layers, function(l) inherits(l$geom, "GeomText"), logical(1))
  expect_true(any(is_text))
  expect_identical(unique(b$data[[which(is_text)[1]]]$family), "serif")
})

test_that("value labels follow the theme font for random effects plots", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  p <- plot_model(m, type = "re", show.values = TRUE) + theme_sjplot(base_family = "serif")
  b <- ggplot2::ggplot_build(p)
  is_text <- vapply(p$layers, function(l) inherits(l$geom, "GeomText"), logical(1))
  expect_true(any(is_text))
  expect_identical(unique(b$data[[which(is_text)[1]]]$family), "serif")
})
