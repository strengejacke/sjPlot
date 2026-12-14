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

test_that("neutral.center draws the neutral category around zero (#869)", {
  skip_if_not_installed("ggrepel")

  items <- data.frame(
    a = rep(1:5, times = c(15, 20, 25, 25, 15)),
    b = rep(1:5, times = c(30, 10, 10, 20, 30))
  )
  share <- c(a = 0.25, b = 0.1)

  # default: neutral bar at the left side
  layers <- ggplot2::ggplot_build(
    plot_likert(items, cat.neutral = 3, catcount = 4, values = "hide")
  )$data
  neutral <- Filter(function(layer) all(c("xmin", "ymin") %in% names(layer)), layers)[[3]]
  expect_equal(min(neutral$ymin), -1, tolerance = 1e-8)

  plot <- plot_likert(items, cat.neutral = 3, catcount = 4, neutral.center = TRUE, values = "hide")
  layers <- ggplot2::ggplot_build(plot)$data
  layers <- Filter(function(layer) all(c("xmin", "ymin") %in% names(layer)), layers)
  expect_length(layers, 3L)
  pos <- layers[[1]]
  neg <- layers[[2]]
  neutral <- layers[[3]]

  # items are plotted bottom to top, i.e. b is at x = 1
  expect_equal(neutral$ymax - neutral$ymin, unname(share[c("b", "a")]), tolerance = 1e-8)
  expect_equal(neutral$ymax, -neutral$ymin, tolerance = 1e-8)

  # bars start at the edge of the neutral bar and keep their proportions
  expect_equal(as.vector(tapply(pos$ymin, pos$xmin, min)), neutral$ymax, tolerance = 1e-8)
  expect_equal(as.vector(tapply(neg$ymax, neg$xmin, max)), neutral$ymin, tolerance = 1e-8)
  expect_equal(as.vector(tapply(pos$ymax - pos$ymin, pos$xmin, sum)), c(0.4, 0.35), tolerance = 1e-8)
  expect_equal(as.vector(tapply(neg$ymax - neg$ymin, neg$xmin, sum)), c(0.5, 0.4), tolerance = 1e-8)

  # the zero line is drawn below the bars and labels, and only once
  geoms <- unname(vapply(plot$layers, function(layer) class(layer$geom)[1], character(1)))
  expect_identical(geoms[1], "GeomHline")
  expect_identical(sum(geoms == "GeomHline"), 1L)

  # default plot: zero line is drawn on top
  default <- plot_likert(items, cat.neutral = 3, catcount = 4, values = "hide")
  geoms <- unname(vapply(default$layers, function(layer) class(layer$geom)[1], character(1)))
  expect_identical(geoms[length(geoms)], "GeomHline")

  # all label styles are drawn
  for (values in c("show", "sum.inside", "sum.outside")) {
    expect_s3_class(
      plot_likert(items, cat.neutral = 3, catcount = 4, neutral.center = TRUE, values = values),
      "ggplot"
    )
  }
})
