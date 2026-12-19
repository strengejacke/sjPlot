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

test_that("align.ci pads both CI limits to a common integer width", {
  m <- lm(disp ~ wt + hp, data = mtcars)
  ci_cells <- function(x) {
    html <- x$page.content
    cells <- regmatches(html, gregexpr("[^>]*&ndash;[^<]*", html))[[1]]
    cells <- gsub("&#8199;", "0", cells, fixed = TRUE)
    cells <- gsub("&#45;", "-", cells, fixed = TRUE)
    cells <- gsub("&nbsp;", "", cells, fixed = TRUE)
    strsplit(cells, "&ndash;", fixed = TRUE)
  }
  int_width <- function(x) nchar(sub("\\..*$", "", x))

  plain <- tab_model(m, use.viewer = FALSE)
  padded <- tab_model(m, align.ci = TRUE, use.viewer = FALSE)

  # default output is unchanged
  expect_false(grepl("&#8199;", plain$page.content, fixed = TRUE))
  expect_match(padded$page.content, "&#8199;", fixed = TRUE)
  # the unpadded limits differ in width, the padded ones do not
  lim <- ci_cells(plain)
  expect_gt(length(unique(int_width(vapply(lim, `[`, "", 1)))), 1)
  lim <- ci_cells(padded)
  expect_length(unique(int_width(vapply(lim, `[`, "", 1))), 1)
  expect_length(unique(int_width(vapply(lim, `[`, "", 2))), 1)
  # padding does not change the numbers
  stripped <- gsub("&#8199;", "", padded$page.content, fixed = TRUE)
  expect_identical(stripped, plain$page.content)
  expect_match(padded$knitr, "&#8199;", fixed = TRUE)
})
