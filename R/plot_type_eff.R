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
  se = NULL,
  pred.scale = "response",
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

  dat <- adjust_marginal_scale(dat, model, se, pred.scale)
  if (pred.scale == "link") show.data <- FALSE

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


# opt-in modifications of ggeffects results: error bars of +/- 1 standard
# error (`se = TRUE`) and predictions on the link scale (`pred.scale = "link"`).
# ggeffects stores standard errors on the link scale, so for non-linear links
# the bars are computed on that scale and back-transformed.
adjust_marginal_scale <- function(dat, model, se = NULL, pred.scale = "response") {
  use_se <- isTRUE(se)
  use_link <- identical(pred.scale, "link")
  if (!use_se && !use_link) {
    return(dat)
  }
  link <- insight::link_function(model)
  linkinv <- insight::link_inverse(model)
  if (is.null(link) || is.null(linkinv) || is.null(dat$std.error)) {
    if (use_link) {
      insight::format_warning("Link scale is not available for this model. Showing the response scale.")
    }
    if (!use_se) return(dat)
    link <- linkinv <- identity
  }
  est <- link(dat$predicted)
  if (use_se) {
    if (is.null(dat$std.error)) {
      insight::format_warning("Standard errors are not available. Showing confidence intervals.")
    } else {
      dat$conf.low <- est - dat$std.error
      dat$conf.high <- est + dat$std.error
    }
  } else {
    dat$conf.low <- link(dat$conf.low)
    dat$conf.high <- link(dat$conf.high)
  }
  if (use_link) {
    dat$predicted <- est
  } else {
    dat$predicted <- linkinv(est)
    dat$conf.low <- linkinv(dat$conf.low)
    dat$conf.high <- linkinv(dat$conf.high)
  }
  dat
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
