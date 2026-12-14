plot_type_eff <- function(
  type,
  model,
  terms,
  ci.lvl,
  pred.type,
  facets,
  show.data,
  show.x.distribution = FALSE,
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
  x_distribution_args <- NULL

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
  if ("x_distribution_args" %in% names(add.args)) {
    x_distribution_args <- eval(add.args[["x_distribution_args"]])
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
      .optional_plot_args(list(
        discrete_x = discrete_x,
        show_x_distribution = show.x.distribution,
        x_distribution_args = x_distribution_args
      ))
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


# Optional arguments of the `plot()` method of ggeffects are only passed on when
# they are requested (not `NULL` or `FALSE`), because they need a version of
# ggeffects that supports them. `args` is a named list; an informative error is
# raised for a requested argument that the installed `plot()` method lacks.
.optional_plot_args <- function(args) {
  args <- Filter(function(i) !is.null(i) && !isFALSE(i), args)
  if (length(args) == 0) {
    return(NULL)
  }
  plot_method <- utils::getS3method("plot", "ggeffects", envir = asNamespace("ggeffects"))
  missing_args <- setdiff(names(args), names(formals(plot_method)))
  if (length(missing_args) > 0) {
    insight::format_error(
      paste0(
        "The argument ", toString(paste0("`", missing_args, "`")),
        " requires a newer version of the {.pkg ggeffects} package."
      )
    )
  }
  args
}
