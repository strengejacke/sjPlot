plot_type_eff <- function(
  type,
  model,
  terms,
  ci.lvl,
  pred.type,
  facets,
  show.data,
  jitter,
  geom.colors,
  axis.title,
  title,
  legend.title,
  axis.lim,
  case,
  show.legend,
  dot.size,
  line.size,
  ...
) {
  if (missing(facets) || is.null(facets)) {
    facets <- FALSE
  }

  pred.type <- switch(pred.type, fe = "fixed", re = "random", pred.type)

  if (type == "pred") {
    dat <- ggeffects::ggpredict(
      model = model,
      terms = terms,
      ci_level = ci.lvl,
      type = pred.type,
      ...
    )
  } else if (type == "emm") {
    dat <- ggeffects::ggemmeans(
      model = model,
      terms = terms,
      ci_level = ci.lvl,
      type = pred.type,
      ...
    )
  } else {
    dat <- ggeffects::ggeffect(
      model = model,
      terms = terms,
      ci_level = ci.lvl,
      ...
    )
  }

  if (is.null(dat)) {
    return(NULL)
  }

  # evaluate dots-arguments
  alpha <- .15
  dodge <- .1
  dot.alpha <- .5
  log.y <- FALSE

  # save number of terms, needed later
  n.terms <- length(insight::find_predictors(
    model,
    component = "conditional",
    flatten = TRUE
  ))

  add.args <- lapply(match.call(expand.dots = FALSE)$`...`, function(x) x)
  if ("alpha" %in% names(add.args)) {
    alpha <- eval(add.args[["alpha"]])
  }
  if ("dodge" %in% names(add.args)) {
    dodge <- eval(add.args[["dodge"]])
  }
  if ("dot.alpha" %in% names(add.args)) {
    dot.alpha <- eval(add.args[["dot.alpha"]])
  }
  if ("log.y" %in% names(add.args)) {
    log.y <- eval(add.args[["log.y"]])
  }

  # select color palette
  if (geom.colors[1] != "bw") {
    if (is.null(terms)) {
      if (facets) {
        geom.colors <- "bw"
        .ngrp <- n.terms
      } else {
        .ngrp <- 1
      }
    } else {
      .ngrp <- dplyr::n_distinct(dat$group)
    }
    geom.colors <- col_check2(geom.colors, .ngrp)
  }

  p <- graphics::plot(
    dat,
    show_ci = !is.na(ci.lvl),
    facets = facets,
    show_data = show.data,
    colors = geom.colors,
    use_theme = FALSE,
    jitter = jitter,
    case = case,
    show_legend = show.legend,
    dot_alpha = dot.alpha,
    alpha = alpha,
    dodge = dodge,
    log_y = log.y,
    dot_size = dot.size,
    line_size = line.size
  )

  # set axis and plot titles. If several plots are returned (no `terms`),
  # `title` may have one element per plot, and `axis.title` may be a list
  # with one element per plot.
  if (inherits(p, "ggplot")) {
    if (!is.null(axis.title)) {
      axis.title <- unlist(axis.title, use.names = FALSE)
      p <- p + .axis_title_labs(axis.title)
    }
    if (!is.null(title)) {
      p <- p + ggplot2::ggtitle(title[1])
    }
  } else {
    n.plots <- length(p)
    if (!is.null(axis.title)) {
      if (!is.list(axis.title)) {
        axis.title <- list(axis.title)
      }
      if (!length(axis.title) %in% c(1, n.plots)) {
        insight::format_error(sprintf(
          "`axis.title` must be a character vector or a list with 1 or %i elements (one per plot), not %i.",
          n.plots,
          length(axis.title)
        ))
      }
      axis.title <- rep_len(axis.title, n.plots)
      p <- purrr::map2(p, axis.title, ~ .x + .axis_title_labs(.y))
    }
    if (!is.null(title)) {
      if (!length(title) %in% c(1, n.plots)) {
        insight::format_error(sprintf(
          "`title` must have 1 or %i elements (one per plot), not %i.",
          n.plots,
          length(title)
        ))
      }
      title <- rep_len(title, n.plots)
      p <- purrr::map2(p, title, ~ .x + ggplot2::ggtitle(.y))
    }
  }

  # set axis and plot titles
  if (!is.null(legend.title)) {
    if (geom.colors[1] == "bw") {
      p <- p +
        ggplot2::labs(linetype = legend.title) +
        ggplot2::guides(colour = "none")
    } else {
      p <- p + ggplot2::labs(colour = legend.title)
    }
  }

  set_marginal_axis_limits(p, axis.lim)
}


set_marginal_axis_limits <- function(plot, axis.lim) {
  if (is.null(axis.lim)) {
    return(plot)
  }

  limits <- if (is.list(axis.lim)) {
    ggplot2::coord_cartesian(xlim = axis.lim[[1]], ylim = axis.lim[[2]])
  } else {
    ggplot2::coord_cartesian(ylim = axis.lim)
  }

  if (inherits(plot, "ggplot")) {
    plot + limits
  } else {
    purrr::map(plot, ~ .x + limits)
  }
}

.axis_title_labs <- function(axis.title) {
  if (length(axis.title) > 1) {
    ggplot2::labs(x = axis.title[1], y = axis.title[2])
  } else {
    ggplot2::labs(y = axis.title)
  }
}
