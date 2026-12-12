test_that("pred.type passes ggeffects prediction types for zero-inflated models", {
  skip_if_not_installed("glmmTMB")

  data("Salamanders", package = "glmmTMB")
  model <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ DOP,
    ziformula = ~DOP,
    family = poisson,
    data = Salamanders
  ))
  nd <- data.frame(DOP = c(0, 1, 2))
  expected_cond <- stats::predict(model, nd, type = "conditional")
  expected_resp <- stats::predict(model, nd, type = "response")

  p_default <- plot_model(model, type = "pred", terms = "DOP [0,1,2]")
  expect_equal(p_default$data$predicted, unname(expected_cond), ignore_attr = TRUE)

  p_zi <- plot_model(
    model,
    type = "pred",
    terms = "DOP [0,1,2]",
    pred.type = "zero_inflated"
  )
  expect_equal(p_zi$data$predicted, unname(expected_resp), ignore_attr = TRUE)
})
