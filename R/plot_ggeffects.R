# Calls the plot() method of ggeffects. The argument `show_x_distribution` is
# only passed on when requested, so that older versions of ggeffects, which do
# not have it, keep working.
plot_ggeffects <- function(dat, facets, show.x.distribution = FALSE, ...) {
  call_args <- list(dat, ...)
  # `facets` may be a missing argument of the caller; plot() then uses its default
  if (!missing(facets)) {
    call_args$facets <- facets
  }
  if (isTRUE(show.x.distribution)) {
    plot_method <- utils::getS3method("plot", "ggeffects", envir = asNamespace("ggeffects"))
    if (!"show_x_distribution" %in% names(formals(plot_method))) {
      insight::format_error(
        paste(
          "`show.x.distribution = TRUE` requires a newer version of package {ggeffects},",
          "whose `plot()` method has the argument `show_x_distribution`."
        )
      )
    }
    call_args$show_x_distribution <- TRUE
  }
  do.call(graphics::plot, call_args)
}
