skip_if_not_installed("sjmisc")
skip_if_not_installed("ggplot2")

data(efc, package = "sjmisc")
efc <- sjmisc::to_factor(efc, c161sex, e42dep, c172code)
m <- lm(neg_c_7 ~ pos_v_4 + c12hour + e42dep + c172code, data = efc)
groups <- c(1, 2, 3, 3, 3, 4, 4)

test_that("group.facets creates one panel per group", {
  p <- plot_model(m, group.terms = groups, group.facets = TRUE)
  expect_s3_class(p$facet, "FacetGrid")
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_identical(nrow(layout), 4L)
  expect_identical(as.character(layout$group.facet), as.character(1:4))
})

test_that("group.facets uses character group names as headings", {
  g <- c("Continuous", "Continuous", "Dependency", "Dependency", "Dependency", "Education", "Education")
  p <- plot_model(m, group.terms = g, group.facets = TRUE)
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_identical(as.character(layout$group.facet), c("Continuous", "Dependency", "Education"))
})

test_that("each panel shows only the terms of its group", {
  p <- plot_model(m, group.terms = groups, group.facets = TRUE)
  b <- ggplot2::ggplot_build(p)
  n_terms <- vapply(b$layout$panel_params, function(x) length(x$y$get_labels()), integer(1))
  expect_identical(unname(n_terms), c(1L, 1L, 3L, 2L))
})

test_that("group.facets works with axis.labels", {
  p <- plot_model(m, group.terms = groups, group.facets = TRUE, axis.labels = letters[1:7])
  b <- ggplot2::ggplot_build(p)
  labs <- lapply(b$layout$panel_params, function(x) as.character(x$y$get_labels()))
  expect_identical(labs, list("g", "f", c("c", "d", "e"), c("a", "b")))
})

test_that("default output is unchanged", {
  p1 <- plot_model(m, group.terms = groups)
  p2 <- plot_model(m, group.terms = groups, group.facets = FALSE)
  expect_s3_class(p1$facet, "FacetNull")
  expect_identical(
    ggplot2::ggplot_build(p1)$data,
    ggplot2::ggplot_build(p2)$data
  )
  expect_false("group.facet" %in% names(p1$data))
})

test_that("group.facets without group.terms has no effect", {
  p <- plot_model(m, group.facets = TRUE)
  expect_s3_class(p$facet, "FacetNull")
})

test_that("group.facets places stan intervals in their own panel", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  data(efc, package = "sjmisc")
  efc <- sjmisc::to_factor(efc, e42dep)
  m <- suppressWarnings(rstanarm::stan_glm(
    neg_c_7 ~ pos_v_4 + c12hour + e42dep,
    data = efc, chains = 1, iter = 500, refresh = 0, seed = 123
  ))
  p <- plot_model(m, group.terms = c(1, 1, 2, 2, 2), group.facets = TRUE)
  b <- ggplot2::ggplot_build(p)
  bars <- b$data[[2]]
  rects <- b$data[[3]]
  expect_equal(as.numeric((rects$xmin + rects$xmax) / 2), as.numeric(bars$x), tolerance = 1e-8)
  expect_identical(as.character(rects$PANEL), as.character(bars$PANEL))
})
