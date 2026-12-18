test_that("view_df knits UTF-8 labels in a non-UTF-8 locale", {
  old_locale <- Sys.getlocale("LC_CTYPE")
  output <- tempfile(fileext = ".html")
  tryCatch({
    Sys.setlocale("LC_CTYPE", "C")
    data <- data.frame(response = c(1L, 2L))
    label <- "\u4e2d\u6587 und \u00e4"
    value_label <- "\u7b2c\u4e00\u9805"
    attr(data$response, "label") <- label
    attr(data$response, "labels") <- stats::setNames(1L, value_label)

    for (remove_spaces in c(TRUE, FALSE)) {
      table <- view_df(
        data, encoding = "big5", file = output,
        remove.spaces = remove_spaces
      )
      fragment <- expect_no_warning(knitr::knit_print(table))
      expect_true(grepl("\u4e2d\u6587 und &auml;", fragment, fixed = TRUE, useBytes = TRUE))
      expect_true(grepl(value_label, fragment, fixed = TRUE, useBytes = TRUE))

      print(table)
      saved <- readLines(output, encoding = "UTF-8")
      expect_true(any(grepl(label, saved, fixed = TRUE, useBytes = TRUE)))
    }
  }, finally = {
    Sys.setlocale("LC_CTYPE", old_locale)
    unlink(output)
  })
})
