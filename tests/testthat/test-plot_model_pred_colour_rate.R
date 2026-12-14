skip_on_cran()
skip_if_not_installed("lme4")
skip_if_not_installed("ggeffects")

# colour, fill and the geom of the first layers of a built plot
layer_info <- function(p) {
  b <- ggplot2::ggplot_build(p)
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  list(
    geoms = geoms,
    colour = lapply(b$data, function(d) unique(as.character(d$colour))),
    fill = lapply(b$data, function(d) unique(as.character(d$fill))),
    data = b$data
  )
}

test_that("colour and color are aliases of colors in plot_model(type = 'pred'), #839", {
  data(mtcars)
  fit <- lme4::lmer(mpg ~ cyl + (1 | carb), data = mtcars)

  for (arg in c("colors", "color", "colour")) {
    p <- do.call(plot_model, setNames(list(fit, "pred", "cyl", "red"), c("model", "type", "terms", arg)))
    info <- layer_info(p)
    expect_identical(info$colour[[which(info$geoms == "GeomLine")]], "red", info = arg)
    expect_identical(info$fill[[which(info$geoms == "GeomRibbon")]], "red", info = arg)
  }

  # default is unchanged
  info <- layer_info(plot_model(fit, type = "pred", terms = "cyl"))
  expect_identical(info$colour[[which(info$geoms == "GeomLine")]], "#e41a1c")
})

test_that("fill sets the fill of the confidence band separately from colors, #839", {
  data(mtcars)
  fit <- lme4::lmer(mpg ~ cyl + (1 | carb), data = mtcars)

  info <- layer_info(plot_model(fit, type = "pred", terms = "cyl", colors = "red", fill = "blue"))
  expect_identical(info$colour[[which(info$geoms == "GeomLine")]], "red")
  expect_identical(info$fill[[which(info$geoms == "GeomRibbon")]], "blue")

  # one fill colour per group
  d <- transform(mtcars, am = factor(am))
  m <- lm(mpg ~ wt * am, data = d)
  info <- layer_info(plot_model(
    m,
    type = "pred",
    terms = c("wt", "am"),
    colors = c("red", "green"),
    fill = c("pink", "lightblue")
  ))
  expect_identical(info$colour[[which(info$geoms == "GeomLine")]], c("red", "green"))
  expect_identical(info$fill[[which(info$geoms == "GeomRibbon")]], c("pink", "lightblue"))

  # the same fill is used for all groups if only one value is given
  info <- layer_info(plot_model(m, type = "pred", terms = c("wt", "am"), fill = "grey"))
  expect_identical(info$fill[[which(info$geoms == "GeomRibbon")]], "grey")

  # a fill vector of the wrong length is ignored with a warning
  expect_warning(
    p <- plot_model(m, type = "pred", terms = c("wt", "am"), fill = c("a", "b", "c")),
    "fill"
  )
  expect_s3_class(p, "ggplot")

  # also for interaction plots
  info <- layer_info(plot_model(m, type = "int", fill = c("pink", "lightblue")))
  expect_identical(info$fill[[which(info$geoms == "GeomRibbon")]], c("pink", "lightblue"))
})

test_that("show.data shows rates for models with offset if the exposure is fixed, #828", {
  skip_if_not_installed("ggeffects", minimum_version = "1.3.1")
  set.seed(1)
  n <- 100
  d <- data.frame(x = runif(n, 0, 10), expo = round(runif(n, 1, 20)))
  d$y <- rpois(n, d$expo * exp(-1 + 0.2 * d$x))
  m <- glm(y ~ x + offset(log(expo)), family = poisson, data = d)

  layer_y <- function(p, geom) {
    info <- layer_info(p)
    info$data[[which(info$geoms == geom)[1]]]$y
  }

  for (mod in list(m)) {
    p_rate <- suppressMessages(plot_model(
      mod, type = "pred", terms = "x [0, 5, 10]", show.data = TRUE, condition = c(expo = 1)
    ))
    # raw data are counts divided by exposure
    expect_equal(sort(layer_y(p_rate, "GeomPoint")), sort(d$y / d$expo))
    # predictions are rates per unit of exposure: exp(b0 + b1 * x)
    expect_equal(
      layer_y(p_rate, "GeomLine"),
      unname(exp(coef(mod)[1] + coef(mod)[2] * c(0, 5, 10))),
      tolerance = 1e-6
    )
  }

  # without a fixed exposure, the raw data are counts
  p_counts <- suppressMessages(plot_model(m, type = "pred", terms = "x", show.data = TRUE))
  expect_equal(sort(layer_y(p_counts, "GeomPoint")), sort(d$y))
})
