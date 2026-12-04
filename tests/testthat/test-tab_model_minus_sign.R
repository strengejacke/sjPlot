test_that("tab_model formats both negative bounds and preserves the CI separator", {
  model <- stats::lm(mpg ~ wt, data = mtcars)
  tab <- suppressWarnings(
    tab_model(model, minus.sign = "NEG", ci.hyphen = " -", show.std = "std"),
    classes = "lifecycle_warning_deprecated"
  )

  expect_match(tab$page.content, ">NEG5.34</td>", fixed = TRUE)
  expect_match(tab$page.content, ">NEG6.49 -NEG4.20</td>", fixed = TRUE)
  expect_match(tab$page.content, ">NEG1.05 -NEG0.68</td>", fixed = TRUE)
  expect_match(tab$page.content, ">33.45 -41.12</td>", fixed = TRUE)
})

test_that("tab_model formats negative estimates and bounds in collapsed cells", {
  model <- stats::lm(mpg ~ wt, data = mtcars)
  tab <- suppressWarnings(
    tab_model(
      model,
      minus.sign = "NEG",
      collapse.ci = TRUE,
      p.style = "stars",
      show.se = TRUE
    ),
    classes = "lifecycle_warning_deprecated"
  )

  expect_match(
    tab$page.content,
    "NEG5.34 <sup>***</sup><br>(NEG6.49&nbsp;&ndash;&nbsp;NEG4.20)",
    fixed = TRUE
  )
})

test_that("tab_model preserves a literal backslash in minus.sign", {
  model <- stats::lm(mpg ~ wt, data = mtcars)
  tab <- suppressWarnings(
    tab_model(model, minus.sign = "\\"),
    classes = "lifecycle_warning_deprecated"
  )

  expect_match(tab$page.content, ">\\5.34</td>", fixed = TRUE)
  expect_match(
    tab$page.content,
    ">\\6.49&nbsp;&ndash;&nbsp;\\4.20</td>",
    fixed = TRUE
  )
})
