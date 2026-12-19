test_that("use.viewer = TRUE shows a table that is also saved to file", {
  skip_if_not_installed("testthat", "3.2.0")
  m <- lm(mpg ~ wt, data = mtcars)
  shown <- 0L
  op <- options(viewer = function(url) shown <<- shown + 1L)
  on.exit(options(op), add = TRUE)
  testthat::local_mocked_bindings(is_interactive = function() TRUE)

  f <- tempfile(fileext = ".html")
  on.exit(unlink(f), add = TRUE)
  builders <- list(
    model = function(...) tab_model(m, ...),
    df = function(...) tab_df(head(mtcars), ...),
    items = function(...) tab_itemscale(mtcars[, 1:4], ...)
  )
  for (b in builders) {
    # default: file only, as before
    unlink(f)
    shown <- 0L
    print(b(file = f))
    expect_true(file.exists(f))
    expect_identical(shown, 0L)
    # explicit FALSE: file only
    print(b(file = f, use.viewer = FALSE))
    expect_identical(shown, 0L)
    # explicit TRUE: file and viewer
    unlink(f)
    print(b(file = f, use.viewer = TRUE))
    expect_true(file.exists(f))
    expect_identical(shown, 1L)
    # no file: viewer, as before
    print(b())
    expect_identical(shown, 2L)
  }
})

test_that("a file is not shown in non-interactive sessions", {
  m <- lm(mpg ~ wt, data = mtcars)
  skip_if_not_installed("testthat", "3.2.0")
  testthat::local_mocked_bindings(is_interactive = function() FALSE)
  shown <- 0L
  op <- options(viewer = function(url) shown <<- shown + 1L)
  on.exit(options(op), add = TRUE)
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f), add = TRUE)
  print(tab_model(m, file = f, use.viewer = TRUE))
  expect_true(file.exists(f))
  expect_identical(shown, 0L)
})
