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
