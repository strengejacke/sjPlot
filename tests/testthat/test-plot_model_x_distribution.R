skip_on_cran()
skip_if_not_installed("ggeffects")
skip_if_not(
  all(c("show_x_distribution", "x_distribution_args") %in% names(formals(
    utils::getS3method("plot", "ggeffects", envir = asNamespace("ggeffects"))
  ))),
  "ggeffects without `show_x_distribution` and `x_distribution_args`"
)

rect_layers <- function(p) {
  which(vapply(p$layers, function(l) inherits(l$geom, "GeomRect"), logical(1)))
}

# #82: distribution of the moderator / x-axis predictor
test_that("plot_model() shows the distribution of the x-axis predictor", {
  data(efc)
  efc$c172code <- as.factor(efc$c172code)
  m <- stats::glm(tot_sc_e ~ c161sex + c172code * neg_c_7, data = efc, family = stats::poisson())

  m2 <- stats::lm(tot_sc_e ~ c12hour * neg_c_7, data = efc)
  for (type in c("pred", "int")) {
    model <- if (type == "pred") m else m2
    terms <- if (type == "pred") c("neg_c_7", "c172code") else NULL
    p0 <- plot_model(model, type = type, terms = terms)
    p1 <- plot_model(model, type = type, terms = terms, show.x.distribution = TRUE)
    expect_length(rect_layers(p0), 0)
    expect_length(rect_layers(p1), 1)
    rd <- ggplot2::ggplot_build(p1)$data[[rect_layers(p1)]]
    # pred: one bar colour per level of c172code. int: the moderator is
    # continuous (mean +/- SD), so the histogram is not split by group
    expect_length(unique(rd$fill), if (type == "pred") 3 else 1)
    expect_gt(max(rd$ymax), min(rd$ymin))
  }
})

test_that("show.x.distribution accepts density and x_distribution_args", {
  data(efc)
  m <- stats::lm(barthtot ~ c12hour + neg_c_7, data = efc)
  p <- plot_model(m, type = "pred", terms = "c12hour", show.x.distribution = "density")
  expect_length(rect_layers(p), 0)
  is_dens <- vapply(p$layers, function(l) "cell" %in% names(l$data), logical(1))
  expect_identical(sum(is_dens), 1L)
  p <- plot_model(
    m,
    type = "pred", terms = "c12hour", show.x.distribution = TRUE,
    x_distribution_args = list(bins = 5)
  )
  expect_lte(nrow(ggplot2::ggplot_build(p)$data[[rect_layers(p)]]), 5)
})

test_that("show.x.distribution is off by default and ignored by other plot types", {
  data(efc)
  m <- stats::lm(barthtot ~ c12hour + neg_c_7, data = efc)
  p <- plot_model(m, type = "pred", terms = "c12hour")
  expect_length(rect_layers(p), 0)
  p <- plot_model(m, type = "pred", terms = "c12hour", show.x.distribution = TRUE)
  rd <- ggplot2::ggplot_build(p)$data[[rect_layers(p)]]
  # one grey histogram without grouping variable
  expect_length(unique(rd$fill), 1)
  expect_equal(sum(rd$xmax - rd$xmin) > 0, TRUE)
  # type "est" is a coefficient plot without x-axis predictor
  p <- plot_model(m, show.x.distribution = TRUE)
  expect_length(rect_layers(p), 0)
})
