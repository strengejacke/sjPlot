test_that("css.centeralign right-aligns the data columns of tab_model()", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  default <- tab_model(m, use.viewer = FALSE)
  right <- tab_model(m, CSS = list(css.centeralign = "text-align:right;"), use.viewer = FALSE)

  expect_match(default$page.style, ".centeralign { text-align:center; }", fixed = TRUE)
  expect_match(right$page.style, ".centeralign { text-align:right; }", fixed = TRUE)
  expect_false(grepl(".centeralign { text-align:center; }", right$page.style, fixed = TRUE))

  # inline styles for knitr output
  td_pattern <- "<td style=\"[^\"]*text-align:(center|right);[^\"]*\">"
  cells <- function(x) regmatches(x$knitr, gregexpr(td_pattern, x$knitr))[[1]]
  expect_true(any(grepl("text-align:right;", cells(right), fixed = TRUE)))
  expect_false(any(grepl("text-align:center;  \">", cells(right), fixed = TRUE)))
})

test_that("align.ci wraps both CI limits in blocks of equal width", {
  m <- lm(disp ~ wt + hp, data = mtcars)
  plain <- tab_model(m, use.viewer = FALSE)
  aligned <- tab_model(m, align.ci = TRUE, use.viewer = FALSE)
  span_pattern <- "<span style='display:inline-block;min-width:[0-9]+ch;text-align:right;'>[^<]*</span>"
  cell_pattern <- paste0(span_pattern, "[^<]*", span_pattern)
  # one CI cell per row, each with a lower and an upper limit
  cells <- regmatches(aligned$page.content, gregexpr(cell_pattern, aligned$page.content))[[1]]
  expect_length(cells, 3)
  widths <- function(cell) {
    as.numeric(regmatches(cell, gregexpr("(?<=min-width:)[0-9]+", cell, perl = TRUE))[[1]])
  }
  w <- do.call(rbind, lapply(cells, widths))
  # the widest value is "-189.65" (lower) and "105.74" (upper), including the minus sign
  expect_identical(unique(w[, 1]), 7)
  expect_identical(unique(w[, 2]), 6)
  # default output has no blocks, and removing the blocks gives the default output
  expect_false(grepl("inline-block", plain$page.content, fixed = TRUE))
  stripped <- gsub("<span style='display:inline-block;[^>]*>([^<]*)</span>", "\\1", aligned$page.content)
  expect_identical(stripped, plain$page.content)
  expect_match(aligned$knitr, "inline-block", fixed = TRUE)
})

test_that("align.ci has no effect with collapse.ci = TRUE", {
  m <- lm(disp ~ wt + hp, data = mtcars)
  expect_identical(
    tab_model(m, collapse.ci = TRUE, align.ci = TRUE, use.viewer = FALSE)$page.content,
    tab_model(m, collapse.ci = TRUE, use.viewer = FALSE)$page.content
  )
})
