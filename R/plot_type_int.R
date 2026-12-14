plot_type_int <- function(
  model,
  mdrt.values,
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
  # interaction terms are separated with ":"
  int.terms <- insight::find_interactions(
    model,
    component = "conditional",
    flatten = TRUE
  )

  # stop if no interaction found

  if (is.null(int.terms)) {
    stop("No interaction term found in model.", call. = FALSE)
  }

  # get interaction terms and model frame

  ia.terms <- purrr::map(
    int.terms,
    ~ sjmisc::trim(unlist(strsplit(.x, "[\\*:]")))
  )
  mf <- insight::get_data(model, verbose = FALSE)

  # transformed terms, like log(x) or scale(x, center = FALSE), are not columns
  # of the model frame, so use the name of the underlying predictor
  ia.terms <- purrr::map(ia.terms, .int_predictor_names, model = model, mf = mf)

  pl <- list()

  # intertate interaction terms

  for (i in seq_along(ia.terms)) {
    ia <- ia.terms[[i]]
    find.fac <- purrr::map_lgl(ia, ~ is_categorical(mf[[.x]]))

    # find all non-categorical variables, except first
    # term, which is considered as being along the x-axis

    check_cont <- ia[-1][!find.fac[2:length(find.fac)]]

    # if we have just categorical as interaction terms,
    # we plot all category values

    if (!sjmisc::is_empty(check_cont)) {
      # get data from continuous interaction terms. we
      # need this to compute the specific values that
      # should be used as group characteristic for the plot

      cont_terms <- dplyr::select(mf, !!check_cont)

      # for quartiles used as moderator values, make sure
      # that the variable's range is large enough to compute
      # quartiles

      mdrt.val <- mv_check(mdrt.values = mdrt.values, cont_terms)

      # prepare terms for ggpredict()-call. terms is a character-vector
      # with term name and values to plot in square brackets

      terms <- purrr::map_chr(check_cont, function(x) {
        if (mdrt.val == "minmax") {
          ct.min <- min(cont_terms[[x]], na.rm = TRUE)
          ct.max <- max(cont_terms[[x]], na.rm = TRUE)
          if (sjmisc::is_float(ct.min) || sjmisc::is_float(ct.max)) {
            sprintf("%s [%.2f,%.2f]", x, ct.min, ct.max)
          } else {
            sprintf("%s [%i,%i]", x, ct.min, ct.max)
          }
        } else if (mdrt.val == "meansd") {
          mw <- mean(cont_terms[[x]], na.rm = TRUE)
          sabw <- stats::sd(cont_terms[[x]], na.rm = TRUE)
          sprintf("%s [%.2f,%.2f,%.2f]", x, mw, mw - sabw, mw + sabw)
        } else if (mdrt.val == "zeromax") {
          ct.max <- max(cont_terms[[x]], na.rm = TRUE)
          if (sjmisc::is_float(ct.max)) {
            sprintf("%s [0,%.2f]", x, ct.max)
          } else {
            sprintf("%s [0,%i]", x, ct.max)
          }
        } else if (mdrt.val == "quart") {
          qu <- as.vector(stats::quantile(cont_terms[[x]], na.rm = TRUE))
          sprintf("%s [%.2f,%.2f,%.2f]", x, qu[3], qu[2], qu[4])
        } else {
          x
        }
      })

      ia[match(check_cont, ia)] <- terms
    }

    # compute marginal effects for interaction terms
    pred.type <- switch(pred.type, fe = "fixed", re = "random", pred.type)

    dat <- ggeffects::ggpredict(
      model = model,
      terms = ia,
      ci_level = ci.lvl,
      type = pred.type,
      ...
    )

    # evaluate dots-arguments

    alpha <- 0.15
    dodge <- 0.1
    dot.alpha <- 0.5
    log.y <- FALSE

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

    # select color palette. use a separate variable, so the palette is
    # recomputed for the number of groups of each interaction term
    pal.colors <- geom.colors
    if (is.null(geom.colors) || geom.colors[1] != "bw") {
      pal.colors <- col_check2(geom.colors, dplyr::n_distinct(dat$group))
    }

    # save plot of marginal effects for interaction terms

    p <- graphics::plot(
      dat,
      show_ci = !is.na(ci.lvl),
      facets = facets,
      show_data = show.data,
      colors = pal.colors,
      jitter = jitter,
      use_theme = FALSE,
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
    if (!is.null(axis.title)) {
      if (length(axis.title) > 1) {
        p <- p + ggplot2::labs(x = axis.title[1], y = axis.title[2])
      } else {
        p <- p + ggplot2::labs(y = axis.title)
      }
    }

    # set axis and plot titles
    if (!is.null(title)) {
      p <- p + ggplot2::ggtitle(title)
    }

    # set axis and plot titles
    if (!is.null(legend.title)) {
      p <- p + ggplot2::labs(colour = legend.title)
    }

    p <- set_marginal_axis_limits(p, axis.lim)

    # add plot result to final return value

    if (length(ia.terms) == 1) {
      pl <- p
    } else {
      pl[[length(pl) + 1]] <- p
    }
  }

  pl
}


is_categorical <- function(x) {
  is.factor(x) || (length(unique(stats::na.omit(x))) < 3)
}


mv_check <- function(mdrt.values, x) {
  # for quartiles used as moderator values, make sure
  # that the variable's range is large enough to compute
  # quartiles

  if (mdrt.values == "quart") {
    if (!is.data.frame(x)) {
      x <- as.data.frame(x)
    }

    mvc <- purrr::map_dbl(
      x,
      ~ length(unique(as.vector(stats::quantile(.x, na.rm = TRUE))))
    )

    if (any(mvc < 3)) {
      # tell user that quart won't work
      message(
        "Could not compute quartiles, too small range of moderator variable. Defaulting `mdrt.values` to `minmax`."
      )
      mdrt.values <- "minmax"
    }
  }

  mdrt.values
}

# returns the names of the predictors in the model frame for interaction terms
# that may contain transformations, e.g. "log(x)" or "LogSt(x, calib = x)"
.int_predictor_names <- function(ia, model, mf) {
  predictors <- insight::find_predictors(model, flatten = TRUE)
  vapply(ia, function(term) {
    if (term %in% names(mf)) {
      return(term)
    }
    tokens <- strsplit(term, "[^[:alnum:]._]+")[[1]]
    hits <- tokens[tokens %in% predictors]
    if (length(hits)) hits[1] else term
  }, character(1), USE.NAMES = FALSE)
}
