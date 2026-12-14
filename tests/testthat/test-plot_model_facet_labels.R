test_that("plot_model facet.labels renames the facets of zero-inflated models", {
  skip_if_not_installed("pscl")
  data("bioChemists", package = "pscl")
  m <- pscl::zeroinfl(art ~ fem + mar + kid5 + ment | kid5 + phd, data = bioChemists)

  facet_levels <- function(p) levels(p$data$wrap.facet)
  p0 <- plot_model(m)
  expect_equal(sort(unique(as.character(p0$data$wrap.facet))), c("conditional", "zero_inflated"))

  p1 <- plot_model(m, facet.labels = c(conditional = "Count model", zero_inflated = "Zero-inflation model"))
  expect_equal(facet_levels(p1), c("Count model", "Zero-inflation model"))
  # estimates stay attached to their component
  expect_equal(
    p1$data$estimate[as.character(p1$data$wrap.facet) == "Zero-inflation model"],
    p0$data$estimate[p0$data$wrap.facet == "zero_inflated"]
  )

  # unnamed labels follow the order of the facets
  p2 <- plot_model(m, facet.labels = c("A", "B"))
  expect_equal(facet_levels(p2), c("A", "B"))
  expect_error(plot_model(m, facet.labels = "A"), "facet.labels")
})

test_that("plot_model facet.labels renames the facets of marginal effects plots", {
  m <- lm(mpg ~ wt * hp * factor(am), data = mtcars)
  # strip labels: the labeller applied to the facet values of the plot
  strips <- function(p) {
    values <- ggplot2::ggplot_build(p)$layout$layout["facet"]
    unlist(p$facet$params$labeller(values), use.names = FALSE)
  }

  p0 <- plot_model(m, type = "pred", terms = c("wt", "hp", "am"))
  expect_equal(strips(p0), c("am = 0", "am = 1"))

  # named labels
  p1 <- plot_model(
    m, type = "pred", terms = c("wt", "hp", "am"),
    facet.labels = c("0" = "Automatic", "1" = "Manual")
  )
  expect_equal(strips(p1), c("Automatic", "Manual"))

  # unnamed labels follow the order of the facets
  p2 <- plot_model(
    m, type = "pred", terms = c("wt", "hp", "am"),
    facet.labels = c("Automatic", "Manual")
  )
  expect_equal(strips(p2), c("Automatic", "Manual"))

  # unmatched facets keep the default label
  p3 <- plot_model(m, type = "pred", terms = c("wt", "hp", "am"), facet.labels = c("1" = "Manual"))
  expect_equal(strips(p3), c("am = 0", "Manual"))

  expect_error(
    plot_model(m, type = "pred", terms = c("wt", "hp", "am"), facet.labels = "A"),
    "facet.labels"
  )
  expect_warning(
    plot_model(m, type = "pred", terms = c("wt", "hp"), facet.labels = c("A", "B")),
    "facet.labels"
  )
})

test_that("plot_model facet.labels renames the facets of interaction plots", {
  d <- mtcars
  d$am <- factor(d$am)
  d$vs <- factor(d$vs)
  m <- lm(mpg ~ wt * am * vs, data = d)
  p <- plot_model(m, type = "int", facet.labels = c("0" = "Automatic", "1" = "Manual"))
  has_facets <- vapply(p, function(x) inherits(x$facet, "FacetWrap"), logical(1))
  expect_true(any(has_facets))
  x <- p[has_facets][[1]]
  values <- ggplot2::ggplot_build(x)$layout$layout["facet"]
  expect_true(all(unlist(x$facet$params$labeller(values)) %in% c("Automatic", "Manual")))
})
