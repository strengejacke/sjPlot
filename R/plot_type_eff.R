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
  discrete_x <- FALSE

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
  if ("discrete_x" %in% names(add.args)) {
    discrete_x <- eval(add.args[["discrete_x"]])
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

  p <- do.call(
    graphics::plot,
    c(
      list(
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
      ),
      .discrete_x_args(discrete_x)
    )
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


# `discrete_x` is only passed to `plot()` when requested, because it needs a
# version of ggeffects that supports it
.discrete_x_args <- function(discrete_x) {
  if (!isTRUE(discrete_x)) {
    return(NULL)
  }
  plot_method <- utils::getS3method("plot", "ggeffects", envir = asNamespace("ggeffects"))
  if (!"discrete_x" %in% names(formals(plot_method))) {
    insight::format_error("`discrete_x` requires a newer version of the {.pkg ggeffects} package.")
  }
  list(discrete_x = TRUE)
}
