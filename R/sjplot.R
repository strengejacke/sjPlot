#' @title Wrapper to create plots and tables within a pipe-workflow
#' @name sjplot
#'
#' @description This function has a pipe-friendly argument-structure, with the
#'              first argument always being the data, followed by variables that
#'              should be plotted or printed as table. The function then transforms
#'              the input and calls the requested sjp.- resp. sjt.-function
#'              to create a plot or table. \cr \cr
#'              Both \code{sjplot()} and \code{sjtab()} support grouped data frames.
#'
#' @param data A data frame. May also be a grouped data frame (see 'Note' and
#'          'Examples').
#' @param ... Names of variables that should be plotted, and also further
#'          arguments passed down to the \pkg{sjPlot}-functions. See 'Examples'.
#' @param fun Plotting function. Refers to the function name of \pkg{sjPlot}-functions.
#'          See 'Details' and 'Examples'.
#'
#' @return See related sjp. and sjt.-functions.
#'
#' @note The \code{...}-argument is used, first, to specify the variables from \code{data}
#'       that should be plotted, and, second, to name further arguments that are
#'       used in the subsequent plotting functions. Refer to the online-help of
#'       supported plotting-functions to see valid arguments.
#'       \cr \cr
#'       \code{data} may also be a grouped data frame (see \code{\link[dplyr]{group_by}})
#'       with up to two grouping variables. Plots are created for each subgroup then.
#'
#' @details Following \code{fun}-values are currently supported:
#'          \describe{
#'             \item{\code{"grpfrq"}}{calls \code{\link{plot_grpfrq}}. The first
#'             two variables in \code{data} are used (and required) to create the plot.
#'             }
#'             \item{\code{"likert"}}{calls \code{\link{plot_likert}}. \code{data}
#'             must be a data frame with items to plot.
#'             }
#'             \item{\code{"stackfrq"}}{calls \code{\link{tab_stackfrq}}.
#'             \code{data} must be a data frame with items to create the table.
#'             }
#'             \item{\code{"xtab"}}{calls \code{\link{plot_xtab}} or \code{\link{tab_xtab}}.
#'             The first two variables in \code{data} are used (and required)
#'             to create the plot or table. For \code{sjtab()}, the argument
#'             \code{by} names the column variable. Then, one table is created for
#'             each of the other selected variables (or all other columns of
#'             \code{data}) crossed with \code{by}, and all tables are combined,
#'             e.g. \code{sjtab(data, q1, q2, q3, by = "gender")}.
#'             }
#'          }
#'
#' @examples
#' library(dplyr)
#' data(efc)
#'
#' # Grouped frequencies
#' efc |> sjplot(e42dep, c172code, fun = "grpfrq")
#'
#' # Grouped frequencies, as box plots
#' efc |> sjplot(e17age, c172code, fun = "grpfrq",
#'                type = "box", geom.colors = "Set1")
#'
#' \dontrun{
#' # table output of grouped data frame
#' efc |>
#'   group_by(e16sex, c172code) |>
#'   select(e42dep, n4pstu, e16sex, c172code) |>
#'   sjtab(fun = "xtab", use.viewer = FALSE) # open all tables in browser
#'}
#' @export
sjplot <- function(data, ..., fun = c("grpfrq", "xtab", "aov1", "likert")) {
  # check if x is a data frame
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)

  # match arguments
  fun <- match.arg(fun)

  # evaluate arguments, generate data
  dots <- match.call(expand.dots = FALSE)[["..."]]
  x <- get_dot_data(data, dots)

  # check remaining arguments
  args <- dots[nzchar(names(dots))]

  p <- NULL
  pl <- NULL

  # do we have a grouped data frame?
  if (inherits(x, "grouped_df")) {
    # get grouped data
    grps <- get_grouped_data(x, selected = dot_names(dots))

    # now plot everything
    for (i in seq_len(nrow(grps))) {
      # copy back labels to grouped data frame
      tmp <- sjlabelled::copy_labels(grps$data[[i]], x)

      # prepare argument list, including title
      tmp.args <- get_grouped_title(x, grps, args, i, sep = "\n")

      # plot
      plots <- plot_sj(tmp, fun, tmp.args)

      # add plots, check for NULL results
      if (!is.null(plots$p)) pl <- c(pl, list(plots$p))
      if (!is.null(plots$pl)) pl <- c(pl, plots$pl)
    }
  } else {
    # plot
    plots <- plot_sj(x, fun, args)
    # we only have one plot call
    p <- plots$p
    pl <- plots$pl
  }

  # print all plots
  if (!is.null(pl)) {
    for (p in pl) suppressWarnings(graphics::plot(p))
    invisible(pl)
  } else {
    suppressWarnings(graphics::plot(p))
    invisible(p)
  }
}


#' @rdname sjplot
#' @export
sjtab <- function(data, ..., fun = c("xtab", "stackfrq")) {
  # check if x is a data frame
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)

  # match fun-arguments
  fun <- match.arg(fun)

  # evaluate arguments, generate data
  dots <- match.call(expand.dots = FALSE)[["..."]]
  x <- get_dot_data(data, dots)

  tabs.list <- list()

  # check remaining arguments
  args <- dots[nzchar(names(dots))]

  # one table for each variable crossed with the variable named in `by`
  if (fun == "xtab" && "by" %in% names(args)) {
    if (inherits(data, "grouped_df")) {
      stop("`by` can not be combined with grouped data.", call. = FALSE)
    }
    by.var <- as.character(eval(args[["by"]]))
    selected <- dot_names(dots[!nzchar(names(dots))])
    selected <- setdiff(if (length(selected) > 0L) selected else colnames(data), by.var)
    selected <- selected[selected %in% colnames(data)]
    if (length(by.var) != 1L || !by.var %in% colnames(data) || length(selected) == 0L) {
      stop("`by` must name one variable of `data`, and `data` needs at least one further variable.", call. = FALSE)
    }
    args[["by"]] <- NULL
    for (v in selected) {
      tabs.list[[length(tabs.list) + 1]] <- tab_sj(data[c(v, by.var)], fun, args)
    }
    return(combine_sjtabs(tabs.list, args))
  }

  # do we have a grouped data frame?
  if (inherits(x, "grouped_df")) {
    # get grouped data
    grps <- get_grouped_data(x, selected = dot_names(dots))

    # now plot everything
    for (i in seq_len(nrow(grps))) {
      # copy back labels to grouped data frame
      tmp <- sjlabelled::copy_labels(grps$data[[i]], x)

      # prepare argument list, including title
      tmp.args <- get_grouped_title(x, grps, args, i, sep = "<br>")

      # table
      tl <- tab_sj(tmp, fun, tmp.args)

      # save list
      tabs.list[[length(tabs.list) + 1]] <- tl
    }

    return(combine_sjtabs(tabs.list, args))
  } else {
    # plot
    tab_sj(x, fun, args)
  }
}


get_grouped_plottitle <- function(x, grps, i, sep = "\n") {
  # prepare title for group
  tp <- get_title_part(x, grps, 1, i)
  title <- sprintf("%s: %s", tp[1], tp[2])

  # do we have another groupng variable?
  if (length(dplyr::group_vars(x)) > 1) {
    # prepare title for group
    tp <- get_title_part(x, grps, 2, i)
    title <- sprintf("%s%s%s: %s", title, sep, tp[1], tp[2])
  }

  title
}


get_grouped_title <- function(x, grps, args, i, sep = "\n") {
  # prepare title for group
  tp <- get_title_part(x, grps, 1, i)
  title <- sprintf("%s: %s", tp[1], tp[2])

  # do we have another groupng variable?
  if (length(dplyr::group_vars(x)) > 1) {
    # prepare title for group
    tp <- get_title_part(x, grps, 2, i)
    title <- sprintf("%s%s%s: %s", title, sep, tp[1], tp[2])
  }

  # add title argument to argument list
  c(args, `title` = title)
}


get_title_part <- function(x, grps, level, i) {
  # prepare title for group
  var.name <- colnames(grps)[level]

  # get values from value labels
  vals <- sjlabelled::get_values(x[[var.name]])
  # if we have no value labels, get values directly
  if (is.null(vals)) vals <- unique(x[[var.name]])
  # find position of value labels for current group
  lab.pos <- which(vals == grps[[var.name]][i])

  # get variable and value labels
  t1 <- sjlabelled::get_label(x[[var.name]], def.value = var.name)
  t2 <- sjlabelled::get_labels(x[[var.name]])[lab.pos]

  # if we have no value label, use value instead
  if (is.null(t2)) t2 <- vals[lab.pos]

  # generate title
  c(t1, t2)
}


#' @importFrom rlang .data
#'
get_grouped_data <- function(x, selected = NULL) {
  # retain observations that are complete wrt grouping vars, then nest
  grps <- x |>
    dplyr::group_modify(~ dplyr::filter(.x, stats::complete.cases(.y))) |>
    tidyr::nest()

  group_vars <- dplyr::group_vars(x)
  selected <- selected[selected %in% names(x)]
  selected_keys <- intersect(selected, group_vars)
  if (length(selected_keys)) {
    grps$data <- lapply(seq_len(nrow(grps)), function(i) {
      group_data <- grps$data[[i]]
      for (key in selected_keys) {
        group_data[[key]] <- rep(grps[[key]][i], nrow(group_data))
      }
      group_data[, selected, drop = FALSE]
    })
  }

  # arrange data
  if (length(group_vars) == 1)
    reihe <- order(grps[[1]])
  else
    reihe <- order(grps[[1]], grps[[2]])
  grps <- grps[reihe, ]

  grps
}


plot_sj <- function(x, fun, args) {
  p <- NULL
  pl <- NULL

  # choose plottype, and call plot-function with or w/o additional arguments
  if (sjmisc::is_empty(args)) {
    if (fun  == "grpfrq") {
      p <- plot_grpfrq(x[[1]], x[[2]])
    } else if (fun  == "likert") {
      p <- plot_likert(x)
    } else if (fun  == "xtab") {
      p <- plot_xtab(x[[1]], x[[2]])
    }
  } else {
    if (fun  == "grpfrq") {
      p <- do.call(plot_grpfrq, args = c(list(var.cnt = x[[1]], var.grp = x[[2]]), args))
    } else if (fun  == "likert") {
      p <- do.call(plot_likert, args = c(list(items = x), args))
    } else if (fun  == "xtab") {
      p <- do.call(plot_xtab, args = c(list(x = x[[1]], grp = x[[2]]), args))
    }
  }

  list(p = p, pl = pl)
}


tab_sj <- function(x, fun, args) {

  # without variable labels, use the column names as headers of xtab tables,
  # because tab_xtab() would deparse the data passed to it

  if (fun == "xtab" && !"var.labels" %in% names(args)) {
    args <- c(
      args,
      list(var.labels = vapply(
        1:2,
        function(.i) sjlabelled::get_label(x[[.i]], def.value = names(x)[.i]),
        character(1)
      ))
    )
  }

  # choose plottype, and call plot-function with or w/o additional arguments
  if (sjmisc::is_empty(args)) {
    if (fun  == "xtab") {
      tab_xtab(x[[1]], x[[2]])
    } else if (fun  == "stackfrq") {
      tab_stackfrq(x)
    }
  } else {
    if (fun  == "stackfrq") {
      do.call(tab_stackfrq, args = c(list(items = x), args))
    } else if (fun  == "xtab") {
      do.call(tab_xtab, args = c(list(var.row = x[[1]], var.col = x[[2]]), args))
    }
  }
}


# combines a list of tables into one table object
combine_sjtabs <- function(tabs.list, args) {
  tl <- tabs.list[[length(tabs.list)]]
  final.table <- paste0(
    tl$header,
    tl$page.style,
    "
</head>
<body>
"
  )

  final.knitr <- ""

  # iterate table list
  for (i in seq_len(length(tabs.list))) {
    final.table <- paste0(final.table, tabs.list[[i]]$page.content, sep = "
<p>&nbsp;</p>
")
    final.knitr <- paste0(final.knitr, tabs.list[[i]]$knitr, sep = "
<p>&nbsp;</p>
")
  }

  # close html tags
  final.table <- paste0(final.table, "
</body>
</html>")

  # return all tables
  structure(
    class = c("sjTable", "sjtab"),
    list(
      page.style = tl$page.style,
      header = tl$header,
      page.content = final.table,
      page.complete = final.table,
      knitr = final.knitr,
      file = eval(args[["file"]]),
      viewer = if (is.null(args[["use.viewer"]])) TRUE else eval(args[["use.viewer"]])
    )
  )
}
