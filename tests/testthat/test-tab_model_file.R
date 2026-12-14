test_that("tab_model writes an HTML table to a file with .doc extension", {
  path <- tempfile(fileext = ".doc")
  on.exit(unlink(path))
  tab <- tab_model(lm(mpg ~ wt, data = mtcars), file = path)
  print(tab)
  expect_true(file.exists(path))
  content <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(content, "<table", fixed = TRUE)
  expect_match(content, "wt", fixed = TRUE)
  # pure ASCII, so Word reads it independent of the system encoding
  expect_false(any(charToRaw(content) > as.raw(127)))
})
