plot_type_est <- function(
  type,
  ci.lvl,
  se,
  tf,
  model,
  terms,
  group.terms,
  rm.terms,
  sort.est,
  title,
  axis.title,
  axis.labels,
  axis.lim,
  grid.breaks,
  show.intercept,
  show.values,
  show.p,
  value.offset,
  digits,
  geom.colors,
  geom.size,
  line.size,
  order.terms,
  vline.color,
  value.size,
  bpe,
  bpe.style,
  bpe.color,
  facets,
  show.zeroinf,
  show.reflvl = FALSE,
  p.threshold,
  p.val,
  vcov.fun,
  vcov.args,
  ci.style,
  p_adjust,
  std.response,
  ...
) {
  if (missing(facets)) {
    facets <- TRUE
  }

  # get tidy output of summary ----

  if (type == "std" || type == "std2") {
    std_method <- switch(type, "std" = "refit", "std2" = "2sd", "refit")
  } else {
    std_method <- FALSE
  }

  dat <- tidy_model(
    model = model,
    ci.lvl = ci.lvl,
    tf = tf,
    type = type,
    bpe = bpe,
    robust = list(vcov.fun = vcov.fun, vcov.args = vcov.args),
    facets = facets,
    show.zeroinf = show.zeroinf,
    p.val = p.val,
    standardize = std_method,
    bootstrap = FALSE,
    iterations = 1000,
    seed = NULL,
    p_adjust = p_adjust,
    std.response = std.response,
    ...
  )

  if (isTRUE(show.reflvl)) {
    dat <- add_reference_rows(dat, model, tf)
  }

  # fix brms coefficient names

  if (inherits(model, "brmsfit")) {
    dat$term <- gsub("^b_", "", dat$term)
  }

  # check if facet groups need to be replaced with title

  if (length(title) > 1) {
    tnames <- names(title)

    if (obj_has_name(dat, "facet") && !is.null(tnames)) {
      if (all(tnames %in% dat$facet)) {
        for (i in tnames) {
          dat$facet[which(dat$facet == i)] <- title[i]
        }
        title <- ""
      }
    }

    if (obj_has_name(dat, "response.level") && !is.null(tnames)) {
      if (all(tnames %in% dat$response.level)) {
        for (i in tnames) {
          dat$response.level[which(dat$response.level == i)] <- title[i]
        }
        title <- ""
      }
    }
  }

  # se needs to be logical from here on
  if (!is.null(se) && !is.logical(se)) {
    se <- TRUE
  }

  # for stan-models, we can define the style of the Bayesian point estimate,
  # which may be a line or a dot.

  if (missing(bpe.style) || is.null(bpe.style)) {
    bpe.style <- "line"
  }
  if (missing(value.size) || is.null(value.size)) {
    value.size <- 4
  }

  plot_model_estimates(
    model = model,
    dat = dat,
    tf = tf,
    se = se,
    terms = terms,
    group.terms = group.terms,
    rm.terms = rm.terms,
    sort.est = sort.est,
    title = title,
    axis.title = axis.title,
    axis.labels = axis.labels,
    axis.lim = axis.lim,
    grid.breaks = grid.breaks,
    show.intercept = show.intercept,
    show.values = show.values,
    show.p = show.p,
    value.offset = value.offset,
    digits = digits,
    geom.colors = geom.colors,
    geom.size = geom.size,
    line.size = line.size,
    bpe.style = bpe.style,
    bpe.color = bpe.color,
    term.order = order.terms,
    vline.color = vline.color,
    value.size = value.size,
    facets = facets,
    p.threshold = p.threshold,
    ci.style = ci.style,
    ...
  )
}


# Adds one row for the reference level of each categorical predictor
# (treatment contrasts), placed before the first coefficient of that
# predictor. The row has no confidence interval and no p-value.
add_reference_rows <- function(dat, model, tf = NULL) {
  model.data <- tryCatch(insight::get_data(model, verbose = FALSE), error = function(e) NULL)
  if (is.null(model.data) || nrow(dat) == 0L) {
    return(dat)
  }
  # estimates are transformed later, except for Bayesian models
  null.value <- if (is.stan(model) && identical(tf, "exp")) 1 else 0
  by.cols <- intersect(c("facet", "response.level", "response"), names(dat))
  grp <- if (length(by.cols) > 0L) interaction(dat[by.cols], drop = TRUE) else factor(rep(1L, nrow(dat)))
  dat$reflvl <- FALSE

  out <- lapply(split(dat, grp), function(part) {
    for (v in names(model.data)) {
      x <- model.data[[v]]
      if (!is.factor(x) && !is.character(x)) next
      lv <- if (is.factor(x)) levels(x) else sort(unique(x))
      if (length(lv) < 2L) next
      coefs <- which(part$term %in% paste0(v, lv[-1L]))
      if (length(coefs) == 0L || paste0(v, lv[1L]) %in% part$term) next
      ref <- part[coefs[1L], , drop = FALSE]
      ref$term <- paste0(v, lv[1L])
      ref$estimate <- null.value
      for (col in intersect(c("std.error", "conf.low", "conf.high", "statistic", "p.value"), names(ref))) {
        ref[[col]] <- NA_real_
      }
      ref$reflvl <- TRUE
      part <- rbind(part[seq_len(coefs[1L] - 1L), , drop = FALSE], ref, part[coefs[1L]:nrow(part), , drop = FALSE])
    }
    part
  })
  res <- do.call(rbind, unname(out))
  rownames(res) <- NULL
  keep <- attributes(dat)[setdiff(names(attributes(dat)), c("names", "row.names", "class"))]
  attributes(res)[names(keep)] <- keep
  add_reference_labels(res, names(model.data))
}

# pretty labels for the added reference rows, in the style of format_parameters()
add_reference_labels <- function(res, vars) {
  pretty.labs <- attr(res, "pretty_names")
  ref.terms <- res$term[res$reflvl]
  if (is.null(pretty.labs) || length(ref.terms) == 0L) {
    return(res)
  }
  ref.vars <- vapply(ref.terms, function(.t) {
    v <- vars[startsWith(.t, vars)]
    v[which.max(nchar(v))]
  }, character(1))
  new.labels <- paste0(ref.vars, " [", substring(ref.terms, nchar(ref.vars) + 1L), "]")
  names(new.labels) <- ref.terms
  attr(res, "pretty_names") <- c(pretty.labs, new.labels)
  res
}
