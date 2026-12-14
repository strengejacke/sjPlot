test_that("title and axis.title work for predictions with a single term", {
  data(efc)
  efc$sex <- factor(efc$c161sex)
  model <- stats::glm(sex ~ e42dep, data = efc, family = stats::binomial())

  p <- plot_model(model, type = "pred", title = "My title")
  expect_s3_class(p, "ggplot")
  expect_identical(p$labels$title, "My title")

  p <- plot_model(model, type = "pred", axis.title = c("Dependency", "Sex"))
  expect_identical(p$labels$x, "Dependency")
  expect_identical(p$labels$y, "Sex")

  p <- plot_model(model, type = "pred", axis.title = "Sex")
  expect_identical(p$labels$y, "Sex")
})

test_that("sort.est sorts the categories of marginal effects plots", {
  d <- mtcars
  d$cyl <- factor(d$cyl, levels = c(6, 4, 8), labels = c("b", "a", "c"))
  m <- lm(mpg ~ cyl + wt, data = d)
  pred <- ggeffects::ggpredict(m, terms = "cyl")
  expected <- as.character(pred$x[order(pred$predicted, decreasing = TRUE)])

  p <- plot_model(m, type = "pred", terms = "cyl", sort.est = TRUE)
  labs <- as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels())
  expect_identical(labs, expected)

  p0 <- plot_model(m, type = "pred", terms = "cyl")
  labs0 <- as.character(ggplot2::ggplot_build(p0)$layout$panel_params[[1]]$x$get_labels())
  expect_identical(labs0, levels(d$cyl))

  # estimates stay attached to their category
  y <- ggplot2::layer_data(p, 1)
  expect_equal(sort(y$y, decreasing = TRUE), y$y)
  expect_equal(y$y, pred$predicted[order(pred$predicted, decreasing = TRUE)])

  # raw data follow the new order
  p2 <- suppressMessages(plot_model(m, type = "pred", terms = "cyl", sort.est = TRUE, show.data = TRUE))
  built <- ggplot2::ggplot_build(p2)$data
  pts <- built[[which.max(vapply(built, nrow, integer(1)))]]
  by_pos <- tapply(pts$y, round(pts$x), mean)
  expect_equal(unname(by_pos), unname(tapply(d$mpg, factor(d$cyl, levels = expected), mean)))
})
