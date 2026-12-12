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
