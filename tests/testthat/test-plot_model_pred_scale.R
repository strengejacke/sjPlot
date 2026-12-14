test_that("se = TRUE draws standard error bars in marginal effects plots", {
  m <- stats::lm(mpg ~ wt, data = mtcars)
  ref <- ggeffects::ggpredict(m, "wt [2,3,4]")
  d <- plot_model(m, type = "pred", terms = "wt [2,3,4]", se = TRUE)$data
  expect_equal(d$conf.low, ref$predicted - ref$std.error, tolerance = 1e-6)
  expect_equal(d$conf.high, ref$predicted + ref$std.error, tolerance = 1e-6)
  d0 <- plot_model(m, type = "pred", terms = "wt [2,3,4]")$data
  expect_equal(d0$conf.low, ref$conf.low, tolerance = 1e-6)
})

test_that("se = TRUE works for glm on the response scale", {
  g <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  ref <- ggeffects::ggpredict(g, "wt [2,3]")
  d <- plot_model(g, type = "pred", terms = "wt [2,3]", se = TRUE)$data
  expect_equal(d$conf.low, stats::plogis(stats::qlogis(ref$predicted) - ref$std.error), tolerance = 1e-6)
})

test_that("pred.scale = 'link' shows log-odds", {
  g <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  d <- plot_model(g, type = "pred", terms = "wt [2,3]", pred.scale = "link")$data
  expect_equal(d$predicted, unname(stats::predict(g, data.frame(wt = c(2, 3)), type = "link")), tolerance = 1e-6)
  d0 <- plot_model(g, type = "pred", terms = "wt [2,3]")$data
  expect_true(all(d0$predicted >= 0 & d0$predicted <= 1))
})

test_that("se and pred.scale work for type = 'int'", {
  g <- stats::glm(am ~ wt * hp, data = mtcars, family = stats::binomial())
  p <- plot_model(g, type = "int", pred.scale = "link", se = TRUE)
  expect_s3_class(p, "ggplot")
  expect_true(any(p$data$predicted < 0))
})

test_that("se = TRUE uses the transformed scale for a log-transformed response", {
  m <- stats::lm(log(mpg) ~ wt, data = mtcars)
  nd <- data.frame(wt = c(2, 3))
  pr <- stats::predict(m, nd, se.fit = TRUE)
  p <- suppressMessages(plot_model(m, type = "pred", terms = "wt [2,3]", se = TRUE))
  d <- as.data.frame(p$data)
  expect_equal(d$predicted, unname(exp(pr$fit)), tolerance = 1e-6)
  expect_equal(d$conf.low, unname(exp(pr$fit - pr$se.fit)), tolerance = 1e-6)
  expect_equal(d$conf.high, unname(exp(pr$fit + pr$se.fit)), tolerance = 1e-6)
})

test_that("pred.scale = 'link' shows the transformed scale for transformed responses", {
  m <- stats::lm(sqrt(mpg) ~ wt, data = mtcars)
  pr <- stats::predict(m, data.frame(wt = c(2, 3)), se.fit = TRUE)
  p <- suppressMessages(plot_model(m, type = "pred", terms = "wt [2,3]", pred.scale = "link", se = TRUE))
  d <- as.data.frame(p$data)
  expect_equal(d$predicted, unname(pr$fit), tolerance = 1e-6)
  expect_equal(d$conf.low, unname(pr$fit - pr$se.fit), tolerance = 1e-6)
})

test_that("se = TRUE matches the delta method / predict() on the link scale for glm", {
  g <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  pr <- stats::predict(g, data.frame(wt = c(2, 3)), se.fit = TRUE, type = "link")
  d <- as.data.frame(plot_model(g, type = "pred", terms = "wt [2,3]", se = TRUE)$data)
  expect_equal(d$conf.low, unname(stats::plogis(pr$fit - pr$se.fit)), tolerance = 1e-6)
  expect_equal(d$conf.high, unname(stats::plogis(pr$fit + pr$se.fit)), tolerance = 1e-6)
  g2 <- stats::glm(carb ~ wt, data = mtcars, family = stats::poisson())
  pr2 <- stats::predict(g2, data.frame(wt = 3), se.fit = TRUE, type = "link")
  d2 <- as.data.frame(plot_model(g2, type = "pred", terms = "wt [3]", se = TRUE)$data)
  expect_equal(d2$conf.high, unname(exp(pr2$fit + pr2$se.fit)), tolerance = 1e-6)
})

test_that("link scale plots have link scale axis labels and title", {
  g <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  p <- plot_model(g, type = "pred", terms = "wt [all]", pred.scale = "link")
  b <- ggplot2::ggplot_build(p)
  labs <- b$layout$panel_params[[1]]$y$get_labels()
  expect_false(any(grepl("%", labs, fixed = TRUE)))
  expect_match(p$labels$title, "log-odds")
  p0 <- plot_model(g, type = "pred", terms = "wt [all]")
  labs0 <- ggplot2::ggplot_build(p0)$layout$panel_params[[1]]$y$get_labels()
  expect_true(any(grepl("%", labs0, fixed = TRUE)))
  pi <- plot_model(
    stats::glm(am ~ wt * hp, data = mtcars, family = stats::binomial()),
    type = "int", pred.scale = "link"
  )
  expect_false(any(grepl("%", ggplot2::ggplot_build(pi)$layout$panel_params[[1]]$y$get_labels(), fixed = TRUE)))
  expect_match(pi$labels$title, "log-odds")
})

test_that("ordinal and multinomial models fall back to the response scale", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  d <- mtcars
  d$g <- factor(d$gear)
  d$w <- d$wt
  o <- MASS::polr(g ~ w, data = d, Hess = TRUE)
  ref <- as.data.frame(ggeffects::ggpredict(o, "w"))
  expect_warning(
    p <- plot_model(o, type = "pred", terms = "w", se = TRUE, pred.scale = "link"),
    "ordinal"
  )
  expect_equal(as.data.frame(p$data)$predicted, ref$predicted, tolerance = 1e-6)
  expect_equal(as.data.frame(p$data)$conf.low, ref$conf.low, tolerance = 1e-6)
  mn <- nnet::multinom(g ~ w, data = d, trace = FALSE)
  expect_warning(
    plot_model(mn, type = "pred", terms = "w", se = TRUE),
    "multinomial"
  )
})
