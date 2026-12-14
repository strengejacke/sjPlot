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

test_that("title and axis.title can be set per plot for several predictions", {
  m <- lm(mpg ~ wt + hp + qsec, data = mtcars)

  p <- plot_model(
    m,
    type = "pred",
    title = c("A", "B", "C"),
    axis.title = list(c("x1", "y1"), c("x2", "y2"), "y3")
  )
  expect_length(p, 3)
  expect_identical(unname(vapply(p, function(i) i$labels$title, character(1))), c("A", "B", "C"))
  expect_identical(unname(vapply(p, function(i) i$labels$x, character(1))), c("x1", "x2", "qsec"))
  expect_identical(unname(vapply(p, function(i) i$labels$y, character(1))), c("y1", "y2", "y3"))

  # a single title and a character vector apply to all plots
  p <- plot_model(m, type = "pred", title = "T", axis.title = c("x", "y"))
  expect_identical(unique(vapply(p, function(i) i$labels$title, character(1))), "T")
  expect_identical(unique(vapply(p, function(i) i$labels$x, character(1))), "x")

  # one plot for grid = TRUE
  p <- plot_model(m, type = "pred", grid = TRUE, title = "T")
  expect_s3_class(p, "ggplot")
  expect_identical(p$labels$title, "T")
})

test_that("title and axis.title of the wrong length for several plots give an error", {
  m <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  expect_error(plot_model(m, type = "pred", title = c("A", "B")), regexp = "`title` must have")
  expect_error(
    plot_model(m, type = "pred", axis.title = list("a", "b")),
    regexp = "`axis.title` must be"
  )
})
