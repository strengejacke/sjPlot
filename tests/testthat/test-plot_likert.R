test_that("Likert labels share the configured text size (#950)", {
  skip_if_not_installed("ggrepel")

  text_geom <- ggplot2::GeomText
  text_defaults <- text_geom$default_aes
  on.exit(text_geom$default_aes <- text_defaults, add = TRUE)

  responses <- data.frame(agreement = rep(1:5, each = 2))
  for (size in c(2, 7)) {
    ggplot2::update_geom_defaults("text", list(size = size))
    plot <- plot_likert(responses, cat.neutral = 3, values = "show")
    layers <- ggplot2::ggplot_build(plot)$data
    labels <- Filter(function(layer) "label" %in% names(layer), layers)
    sizes <- vapply(labels, function(layer) unique(layer$size), numeric(1))

    expect_identical(sizes, rep(size, 3L))
  }
})
