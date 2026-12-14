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

  dat <- adjust_marginal_scale(dat, model, se, pred.scale, pred.type)
  if (isTRUE(attr(dat, "sj_link"))) show.data <- FALSE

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
# ggeffects stores standard errors on the scale of the linear predictor, i.e.
# the link scale of a GLM or the transformed scale of a transformed response
# such as `log(y)`. The bars are computed on that scale and back-transformed.
# The scale is only well defined for models with one linear predictor. For
# ordinal, multinomial, categorical and zero-inflated predictions the
# standard error belongs to the latent predictor, not to the plotted
# probabilities, so confidence intervals on the response scale are kept.
# The result carries the attribute `sj_link = TRUE` if link scale is shown.
adjust_marginal_scale <- function(dat, model, se = NULL, pred.scale = "response", pred.type = "fixed") {
  use_se <- isTRUE(se)
  use_link <- identical(pred.scale, "link")
  if (!use_se && !use_link) {
    return(dat)
  }
  fun <- marginal_scale_functions(dat, model, pred.type)
  if (is.character(fun)) {
    insight::format_warning(paste(fun, "Showing confidence intervals on the response scale."))
    return(dat)
  }
  est <- fun$link(dat$predicted)
  if (use_se) {
    dat$conf.low <- est - dat$std.error
    dat$conf.high <- est + dat$std.error
  } else {
    dat$conf.low <- fun$link(dat$conf.low)
    dat$conf.high <- fun$link(dat$conf.high)
  }
  if (use_link) {
    dat$predicted <- est
    dat <- set_link_scale_labels(dat)
  } else {
    dat$predicted <- fun$linkinv(est)
    dat$conf.low <- fun$linkinv(dat$conf.low)
    dat$conf.high <- fun$linkinv(dat$conf.high)
  }
  dat
}

# ggeffects labels logistic models in percent and as probabilities
set_link_scale_labels <- function(dat) {
  resp <- attr(dat, "response.name")
  if (is.null(resp)) resp <- "response"
  logit <- identical(attr(dat, "logistic"), "1")
  attr(dat, "logistic") <- "0"
  attr(dat, "title") <- if (logit) {
    paste0("Predicted log-odds of ", resp)
  } else {
    paste0("Predicted values of ", resp, " (link scale)")
  }
  attr(dat, "sj_link") <- TRUE
  dat
}

# returns list(link, linkinv) of the scale of `std.error`, or a character
# string with the reason if that scale is not defined
marginal_scale_functions <- function(dat, model, pred.type) {
  reason <- marginal_scale_unsupported(model, pred.type)
  if (!is.null(reason)) {
    return(reason)
  }
  link <- insight::link_function(model)
  linkinv <- insight::link_inverse(model)
  if (is.null(dat$std.error) || is.null(link) || is.null(linkinv)) {
    return("Standard errors or the link function are not available for this model.")
  }
  # a transformed response (e.g. `log(y)`) is back-transformed by ggeffects,
  # while the standard errors stay on the transformed scale
  if (identical(insight::find_transformation(model), "identity")) {
    return(list(link = link, linkinv = linkinv))
  }
  trans <- tryCatch(insight::get_transformation(model), error = function(e) NULL)
  ok <- !is.null(trans) && is.function(trans$transformation) && is.function(trans$inverse) &&
    isTRUE(all.equal(trans$inverse(trans$transformation(dat$predicted)), dat$predicted)) &&
    isTRUE(all.equal(link(1.5), 1.5))
  if (!ok) {
    return("The transformation of the response is not supported.")
  }
  list(link = trans$transformation, linkinv = trans$inverse)
}

marginal_scale_unsupported <- function(model, pred.type) {
  info <- tryCatch(insight::model_info(model), error = function(e) NULL)
  if (!is.null(info) && is.null(info$is_ordinal) && is.list(info[[1]])) {
    info <- info[[1]]
  }
  if (isTRUE(info$is_ordinal) || isTRUE(info$is_multinomial) || isTRUE(info$is_categorical)) {
    return("Standard errors and link scale are not supported for ordinal, multinomial and categorical models.")
  }
  if (pred.type %in% c("zero_inflated", "zero_inflated_random", "zi_prob", "zi.prob", "zero_inflated.random")) {
    return("Standard errors and link scale are not supported for zero-inflated predictions.")
  }
  NULL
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
