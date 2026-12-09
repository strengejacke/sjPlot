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
