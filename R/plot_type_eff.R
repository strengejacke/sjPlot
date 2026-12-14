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
  sort.est = NULL,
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

  if (isTRUE(sort.est)) {
    dat <- sort_marginal_effects(dat)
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

  # set axis and plot titles
  if (!is.null(axis.title) && !is.null(terms)) {
    if (length(axis.title) > 1) {
      p <- p + ggplot2::labs(x = axis.title[1], y = axis.title[2])
    } else {
      p <- p + ggplot2::labs(y = axis.title)
    }
  } else if (!is.null(axis.title) && is.null(terms)) {
    if (length(axis.title) > 1) {
      p <- if (inherits(p, "ggplot")) {
        p + ggplot2::labs(x = axis.title[1], y = axis.title[2])
      } else {
        purrr::map(
          p,
          ~ .x + ggplot2::labs(x = axis.title[1], y = axis.title[2])
        )
      }
    } else {
      p <- if (inherits(p, "ggplot")) {
        p + ggplot2::labs(y = axis.title)
      } else {
        purrr::map(p, ~ .x + ggplot2::labs(y = axis.title))
      }
    }
  }

  # set axis and plot titles
  if (!is.null(title) && !is.null(terms)) {
    p <- p + ggplot2::ggtitle(title)
  } else if (!is.null(title) && is.null(terms)) {
    p <- if (inherits(p, "ggplot")) {
      p + ggplot2::ggtitle(title)
    } else {
      purrr::map(p, ~ .x + ggplot2::ggtitle(title))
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


# Reorders the categories of a factor on the x-axis by their mean predicted
# value (descending). Numeric x-axes are left unchanged.
sort_marginal_effects <- function(dat) {
  if (!is.factor(dat$x)) {
    return(dat)
  }
  old.levels <- levels(dat$x)
  mean.pred <- tapply(dat$predicted, dat$x, mean, na.rm = TRUE)
  new.levels <- names(sort(mean.pred[old.levels], decreasing = TRUE))
  dat$x <- factor(dat$x, levels = new.levels)
  dat <- dat[order(dat$x), , drop = FALSE]
  rawdata <- attr(dat, "rawdata")
  if (!is.null(rawdata) && "x" %in% names(rawdata)) {
    # raw data store the position of each category in the old order
    rawdata$x <- match(old.levels, new.levels)[rawdata$x]
    attr(dat, "rawdata") <- rawdata
  }
  if (!is.null(attr(dat, "x.axis.labels"))) {
    attr(dat, "x.axis.labels") <- new.levels
  }
  dat
}
