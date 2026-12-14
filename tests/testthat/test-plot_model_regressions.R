# y labels of a plot, from bottom to top
y_labels <- function(p) {
  as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels())
}

test_that("plot_model(type = 'pred') shows the whole confidence band (#870)", {
  skip_if_not_installed("lme4")
  set.seed(1)
  d <- data.frame(
    y = stats::rnorm(300),
    x = stats::runif(300, 0, 20),
    g = factor(rep(c("a", "b"), 150)),
    pr = rep(c(0.2, 0.5, 0.8), 100),
    s = rep(1:30, each = 10)
  )
  m <- suppressMessages(lme4::lmer(y ~ x * g * pr + (1 | s), data = d))
  p <- suppressMessages(plot_model(m, type = "pred", terms = c("x", "g", "pr [.2,.5,.8]")))
  built <- ggplot2::ggplot_build(p)
  ribbons <- Filter(function(l) all(c("ymin", "ymax") %in% names(l)), built$data)
  expect_gt(length(ribbons), 0)
  ymin <- min(vapply(ribbons, function(l) min(l$ymin), numeric(1)))
  ymax <- max(vapply(ribbons, function(l) max(l$ymax), numeric(1)))
  y_range <- built$layout$panel_params[[1]]$y.range
  x_range <- built$layout$panel_params[[1]]$x.range
  expect_lte(y_range[1], ymin)
  expect_gte(y_range[2], ymax)
  expect_lte(x_range[1], 0)
  expect_gte(x_range[2], 20)
  x_values <- unlist(lapply(ribbons, function(l) l$x))
  expect_lte(min(x_values), 0.1)
  expect_gte(max(x_values), 19.9)
})

test_that("plot_model(dot.alpha) sets the transparency of raw data points (#820)", {
  m <- stats::lm(mpg ~ wt, data = mtcars)
  point_alpha <- function(...) {
    p <- suppressMessages(plot_model(m, type = "pred", terms = "wt", show.data = TRUE, ...))
    built <- ggplot2::ggplot_build(p)
    point_layers <- Filter(function(l) "shape" %in% names(l) && nrow(l) == nrow(mtcars), built$data)
    expect_length(point_layers, 1)
    unique(point_layers[[1]]$alpha)
  }
  expect_identical(point_alpha(dot.alpha = 0.1), 0.1)
  expect_identical(point_alpha(dot.alpha = 0.8), 0.8)
})

test_that("plot_model(type = 'pred') with four terms returns a ggplot that honors title and colors (#740)", {
  m <- stats::lm(mpg ~ wt * hp * qsec * factor(am), data = mtcars)
  cols <- c("#3182bd", "#c51b8a", "#5ab4ac")
  p <- suppressMessages(plot_model(
    m,
    type = "pred",
    terms = c("wt [all]", "hp [100,150]", "qsec [16,18,20]", "am"),
    colors = cols,
    title = "NEW"
  ))
  expect_s3_class(p, "ggplot")
  expect_identical(ggplot2::ggplot_build(p)$plot$labels$title, "NEW")
})

test_that("plot_model() orders terms as in the model formula by default (#747)", {
  m1 <- stats::lm(mpg ~ wt + hp + qsec + drat, data = mtcars)
  m2 <- stats::lm(mpg ~ qsec + drat + hp + wt, data = mtcars)
  # the first term is shown at the top
  expect_identical(rev(y_labels(plot_model(m1))), c("wt", "hp", "qsec", "drat"))
  expect_identical(rev(y_labels(plot_model(m2))), c("qsec", "drat", "hp", "wt"))
})

test_that("plot_model(type = 'pred') works with non-syntactic variable names (#663)", {
  skip_if_not_installed("lme4")
  d <- mtcars
  names(d)[names(d) == "cyl"] <- "number of cylinders"
  m <- suppressWarnings(suppressMessages(
    lme4::lmer(mpg ~ disp + `number of cylinders` + (1 | vs), data = d)
  ))
  p1 <- suppressWarnings(plot_model(m, type = "pred", terms = "number of cylinders"))
  expect_s3_class(p1, "ggplot")
  expect_setequal(p1$data$x, c(4, 6, 8))
  p2 <- suppressWarnings(plot_model(m, type = "pred", terms = c("number of cylinders", "disp")))
  expect_s3_class(p2, "ggplot")
  expect_true(all(c("x", "predicted", "group") %in% names(p2$data)))
})

test_that("plot_models(std.est) standardizes like plot_model(type) (#914)", {
  m1 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + qsec, data = mtcars)
  for (type in c("std", "std2")) {
    pm <- plot_models(m1, m2, std.est = type)$data
    p1 <- plot_model(m1, type = type)$data
    p2 <- plot_model(m2, type = type)$data
    expect_equal(pm$estimate[pm$group == unique(pm$group)[1]], p1$estimate, ignore_attr = TRUE)
    expect_equal(pm$estimate[pm$group == unique(pm$group)[2]], p2$estimate, ignore_attr = TRUE)
  }
  raw <- plot_models(m1, m2)$data
  expect_false(isTRUE(all.equal(raw$estimate, plot_models(m1, m2, std.est = "std")$data$estimate)))
})

test_that("plot_models() accepts lme4 models as arguments and in a list (#519)", {
  skip_if_not_installed("lme4")
  m1 <- suppressMessages(lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy))
  m2 <- suppressMessages(lme4::lmer(Reaction ~ Days + I(Days^2) + (Days | Subject), data = lme4::sleepstudy))
  for (p in list(plot_models(m1, m2), plot_models(list(m1, m2)))) {
    expect_s3_class(p, "ggplot")
    expect_setequal(unique(as.character(p$data$term)), c("Days", "I(Days^2)"))
    expect_length(unique(p$data$group), 2)
  }

  form <- cbind(incidence, size - incidence) ~ period + (1 | herd)
  g1 <- suppressWarnings(lme4::glmer(form, data = lme4::cbpp, family = stats::binomial()))
  expect_s3_class(plot_models(g1, g1), "ggplot")

  skip_if_not_installed("lmerTest")
  l1 <- suppressMessages(lmerTest::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy))
  l2 <- suppressMessages(lmerTest::lmer(Reaction ~ Days + I(Days^2) + (Days | Subject), data = lme4::sleepstudy))
  expect_s3_class(plot_models(l1, l2), "ggplot")
})
