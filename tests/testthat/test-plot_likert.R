test_that("Likert bars honor outline size and color", {
  check_outlines <- function() {
    geom_names <- c(
      "Abline", "Area", "Bar", "Boxplot", "Density", "Dotplot", "Errorbar",
      "Errorbarh", "Hline", "Line", "Point", "Text", "Tile"
    )
    geoms <- mget(paste0("Geom", geom_names), asNamespace("ggplot2"))
    if (!inherits(ggplot2::GeomCol, "GeomBar")) {
      geoms$col <- ggplot2::GeomCol
    }
    defaults <- lapply(geoms, function(geom) get0("default_aes", geom, inherits = FALSE))
    theme <- ggplot2::theme_get()
    on.exit({
      for (i in seq_along(geoms)) {
        geom <- geoms[[i]]
        if (is.null(defaults[[i]])) {
          if (exists("default_aes", geom, inherits = FALSE)) {
            rm(list = "default_aes", envir = geom)
          }
        } else {
          geom$default_aes <- defaults[[i]]
        }
      }
      ggplot2::theme_set(theme)
    })

    items <- data.frame(q1 = rep(1:5, each = 3), q2 = rep(5:1, times = 3))
    set_theme(
      base = ggplot2::theme_bw(),
      geom.outline.color = "blue",
      geom.outline.size = 0
    )
    built <- ggplot2::ggplot_build(plot_likert(items, cat.neutral = 3, values = "hide"))
    expect_true(all(is.na(built$data[[1]]$colour)))
    expect_true(all(is.na(built$data[[2]]$colour)))

    set_theme(
      base = ggplot2::theme_bw(),
      geom.outline.color = "blue",
      geom.outline.size = 2
    )
    built <- ggplot2::ggplot_build(plot_likert(items, cat.neutral = 3, values = "hide"))
    bars <- built$data[[1]]
    width <- if ("linewidth" %in% names(bars)) "linewidth" else "size"
    expect_identical(unique(bars$colour), "blue")
    expect_identical(unique(bars[[width]]), 2)
  }
  check_outlines()
})
    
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

test_that("Likert labels share the configured text color and alpha (#775)", {
  skip_if_not_installed("ggrepel")

  text_geom <- ggplot2::GeomText
  text_defaults <- text_geom$default_aes
  on.exit(text_geom$default_aes <- text_defaults, add = TRUE)

  ggplot2::update_geom_defaults("text", list(colour = "red", alpha = 0.5))
  plot <- plot_likert(data.frame(agreement = rep(1:5, each = 2)), cat.neutral = 3, values = "show")
  layers <- ggplot2::ggplot_build(plot)$data
  labels <- Filter(function(layer) "label" %in% names(layer), layers)

  expect_identical(unlist(lapply(labels, function(layer) unique(layer$colour))), rep("red", 3L))
  expect_identical(unlist(lapply(labels, function(layer) unique(layer$alpha))), rep(0.5, 3L))
})

test_that("neutral.left keeps the neutral category left with reverse.scale", {
  skip_if_not_installed("ggrepel")
  items <- data.frame(q1 = rep(1:5, each = 3), q2 = rep(5:1, times = 3))
  neutral_center <- function(...) {
    gp <- plot_likert(items, cat.neutral = 3, ...)
    built <- ggplot2::ggplot_build(gp)
    # the neutral bar is the last geom_rect layer. geom_bar() layers inherit from
    # GeomRect, and scale_y_reverse() negates the values in the built data.
    is_rect <- vapply(gp$layers, function(.l) inherits(.l$geom, "GeomRect"), logical(1))
    rect <- built$data[is_rect][[sum(is_rect)]]
    mean(c(rect$ymin, rect$ymax))
  }
  expect_equal(neutral_center(values = "hide"), -0.9)
  # default: reversing the scale moves the neutral bar to the right side
  expect_equal(neutral_center(values = "hide", reverse.scale = TRUE), 0.9)
  # with neutral.left, the neutral bar stays at the left side
  expect_equal(neutral_center(values = "hide", reverse.scale = TRUE, neutral.left = TRUE), -0.9)
  expect_equal(
    neutral_center(values = "hide", reverse.scale = TRUE, neutral.left = TRUE),
    neutral_center(values = "hide")
  )
  # other value label styles are drawn without error
  for (v in c("show", "sum.inside", "sum.outside")) {
    expect_s3_class(
      plot_likert(items, cat.neutral = 3, reverse.scale = TRUE, neutral.left = TRUE, values = v),
      "ggplot"
    )
  }
})
