plot_point_estimates <- function(
  model,
  dat,
  tf,
  title,
  axis.labels,
  axis.title,
  axis.lim,
  grid.breaks,
  show.values,
  value.offset,
  geom.size,
  line.size,
  geom.colors,
  bpe.style,
  bpe.color,
  vline.color,
  value.size,
  facets,
  ci.style,
  group.facets = FALSE,
  ...
) {
  # some defaults...

  size.inner <- .07
  spacing <- .4
  width <- if (is.stan(model)) .06 else 0

  # check additional arguments, for stan-geoms

  add.args <- lapply(match.call(expand.dots = FALSE)$`...`, function(x) x)
  if ("size.inner" %in% names(add.args)) {
    size.inner <- eval(add.args[["size.inner"]])
  }
  if ("width" %in% names(add.args)) {
    width <- eval(add.args[["width"]])
  }
  if ("spacing" %in% names(add.args)) {
    spacing <- eval(add.args[["spacing"]])
  }

  # need some additional data, for stan-geoms

  dat$xpos <- sjlabelled::as_numeric(dat$term, start.at = 1)
  dat$xmin <- dat$xpos - (geom.size * size.inner)
  dat$xmax <- dat$xpos + (geom.size * size.inner)

  # set default for empty titles/labels

  if (sjmisc::is_empty(title)) {
    title <- NULL
  }
  if (sjmisc::is_empty(axis.labels)) {
    axis.labels <- attributes(dat)$pretty_names
  }
  if (sjmisc::is_empty(axis.title)) {
    axis.title <- NULL
  }

  # if we have non-estimable coefficients (i.e. missings)
  # remove them here

  no_coefficient <- which(is.na(dat$estimate))
  if (length(no_coefficient) > 0) {
    dat <- dat[-no_coefficient, ]
  }

  # axis limits and tick breaks for y-axis

  axis.scaling <- axis_limits_and_ticks(
    axis.lim = axis.lim,
    min.val = min(dat$conf.low),
    max.val = max(dat$conf.high),
    grid.breaks = grid.breaks,
    exponentiate = isTRUE(tf == "exp"),
    min.est = min(dat$estimate),
    max.est = max(dat$estimate)
  )

  # based on current ggplot theme, highlights vertical default line

  yintercept = dplyr::if_else(isTRUE(tf == "exp"), 1, 0)
  layer_vertical_line <- geom_intercept_line(
    yintercept,
    axis.scaling,
    vline.color
  )

  # check whether we have a multinomial log. reg. model
  multinomial <- obj_has_name(dat, "response.level")

  # basis aes mapping

  if (multinomial) {
    p <- ggplot2::ggplot(
      dat,
      ggplot2::aes(
        x = .data$term,
        y = .data$estimate,
        colour = .data$response.level,
        fill = .data$response.level
      )
    )
  } else {
    p <- ggplot2::ggplot(
      dat,
      ggplot2::aes(
        x = .data$term,
        y = .data$estimate,
        colour = .data$group,
        fill = .data$group
      )
    )
  }

  if (is.stan(model)) {
    if (ci.style == "whisker") {
      hdi_alpha <- 1
      dot.fac <- 1.2
    } else {
      hdi_alpha <- .5
      dot.fac <- 3
    }

    # special setup for rstan-models
    p <- p + layer_vertical_line

    if (ci.style == "whisker") {
      p <- p +
        ggplot2::geom_errorbar(
          ggplot2::aes(ymin = .data$conf.low, ymax = .data$conf.high),
          size = line.size,
          width = width
        )
    } else {
      p <- p +
        ggplot2::geom_rect(
          ggplot2::aes(
            ymin = .data$conf.low,
            ymax = .data$conf.high,
            xmin = .data$xmin,
            xmax = .data$xmax
          ),
          alpha = hdi_alpha,
          colour = "white",
          size = .5
        )
    }

    # only add inner region if requested
    if (size.inner > 0) {
      p <- p +
        ggplot2::geom_rect(
          ggplot2::aes(
            ymin = .data$conf.low50,
            ymax = .data$conf.high50,
            xmin = .data$xmin,
            xmax = .data$xmax
          ),
          alpha = hdi_alpha,
          colour = "white",
          size = .5
        )
    }

    # define style for Bayesian point estimate
    if (bpe.style == "line") {
      if (is.null(bpe.color)) {
        p <- p +
          ggplot2::geom_segment(
            ggplot2::aes(
              x = .data$xmin,
              xend = .data$xmax,
              y = .data$estimate,
              yend = .data$estimate
            ),
            size = geom.size * .9
          )
      } else {
        p <- p +
          ggplot2::geom_segment(
            ggplot2::aes(
              x = .data$xmin,
              xend = .data$xmax,
              y = .data$estimate,
              yend = .data$estimate
            ),
            colour = bpe.color,
            size = geom.size * .9
          )
      }
    } else if (is.null(bpe.color)) {
      p <- p +
        ggplot2::geom_point(
          ggplot2::aes(y = .data$estimate),
          fill = "white",
          size = geom.size * dot.fac
        )
    } else {
      p <- p +
        ggplot2::geom_point(
          ggplot2::aes(y = .data$estimate),
          fill = "white",
          colour = bpe.color,
          size = geom.size * dot.fac
        )
    }
  } else {
    # setup base plot
    p <- p + layer_vertical_line

    if (multinomial) {
      p <- p +
        ggplot2::geom_point(
          size = geom.size,
          position = ggplot2::position_dodge(width = spacing)
        ) +
        ggplot2::geom_errorbar(
          ggplot2::aes(ymin = .data$conf.low, ymax = .data$conf.high),
          position = ggplot2::position_dodge(width = spacing),
          width = width,
          linewidth = line.size
        )
    } else {
      p <- p +
        ggplot2::geom_point(size = geom.size) +
        ggplot2::geom_errorbar(
          ggplot2::aes(ymin = .data$conf.low, ymax = .data$conf.high),
          width = width,
          linewidth = line.size
        )
    }
  }

  # set up base aes, either with or w/o groups

  p <- p + ggplot2::coord_flip()

  if (multinomial) {
    col.len <- dplyr::n_distinct(dat$response.level)
    # remove legend
    p <- p + ggplot2::guides(fill = "none")
  } else {
    col.len <- dplyr::n_distinct(dat$group)
    # remove legend
    p <- p + ggplot2::guides(colour = "none", fill = "none")
  }

  # add value labels

  if (show.values) {
    p <- p +
      ggplot2::geom_text(
        ggplot2::aes(label = .data$p.label),
        nudge_x = value.offset,
        show.legend = FALSE,
        size = value.size
      )
  }

  # group headings: panels in order of appearance of the groups

  is_zeroinf <- obj_has_name(dat, "wrap.facet") &&
    dplyr::n_distinct(dat$wrap.facet, na.rm = TRUE) > 1
  use_group_facets <- isTRUE(group.facets) && !multinomial && !is_zeroinf

  if (use_group_facets) {
    dat$group.facet <- factor(dat$group, levels = unique(dat$group))
    # numeric positions of the stan geoms restart in each panel
    dat$xpos <- stats::ave(
      as.integer(dat$term),
      dat$group.facet,
      FUN = function(i) match(i, sort(unique(i)))
    )
    dat$xmin <- dat$xpos - (geom.size * size.inner)
    dat$xmax <- dat$xpos + (geom.size * size.inner)
    p$data <- dat
    # unnamed axis labels are matched by position, which breaks when each
    # panel only shows its own terms
    unnamed <- !is.null(axis.labels) && is.null(names(axis.labels))
    if (unnamed && length(axis.labels) == nlevels(dat$term)) {
      names(axis.labels) <- levels(dat$term)
    }
  }

  # set axis labels

  if (!is.null(axis.labels)) {
    p <- p + ggplot2::scale_x_discrete(labels = axis.labels)
  }

  # we need transformed scale for exponentiated estimates

  has_zeroinf <- (obj_has_name(dat, "wrap.facet") &&
    dplyr::n_distinct(dat$wrap.facet, na.rm = TRUE) > 1)

  if (isTRUE(tf == "exp")) {
    if (has_zeroinf) {
      p <- p + ggplot2::scale_y_continuous(trans = "log10")
    } else {
      p <- p +
        ggplot2::scale_y_continuous(
          trans = "log10",
          limits = axis.scaling$axis.lim,
          breaks = axis.scaling$ticks,
          labels = prettyNum
        )
    }
  } else {
    if (has_zeroinf) {} else {
      p <- p +
        ggplot2::scale_y_continuous(
          limits = axis.scaling$axis.lim,
          breaks = axis.scaling$ticks,
          labels = axis.scaling$ticks
        )
    }
  }

  # set colors

  p <- p +
    ggplot2::scale_colour_manual(values = col_check2(geom.colors, col.len)) +
    ggplot2::scale_fill_manual(values = col_check2(geom.colors, col.len))

  # facets?

  has_facet <- obj_has_name(dat, "facet") &&
    dplyr::n_distinct(dat$facet, na.rm = TRUE) > 1
  if (use_group_facets) {
    p <- p +
      ggplot2::facet_grid(
        rows = ggplot2::vars(.data$group.facet),
        cols = if (has_facet) ggplot2::vars(.data$facet),
        scales = "free_y",
        space = "free_y",
        switch = "y"
      ) +
      ggplot2::theme(
        strip.placement = "outside",
        strip.text.y.left = ggplot2::element_text(angle = 0, hjust = 1)
      )
  } else if (has_facet) {
    p <- p +
      ggplot2::facet_grid(~facet)
  } else if (has_zeroinf) {
    p <- p +
      ggplot2::facet_wrap(~wrap.facet, ncol = 1, scales = "free")
  }

  # set axis and plot titles

  if (length(axis.title) > 1) {
    axis.title <- axis.title[1]
  }

  p <-
    p +
    ggplot2::labs(
      x = NULL,
      y = axis.title,
      title = title
    )

  # for multinomial models, set response variable name as name for legend
  if (multinomial) {
    p <- p + ggplot2::labs(colour = insight::find_response(model))
  }

  p
}
