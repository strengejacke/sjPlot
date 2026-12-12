test_that("parse_terms() expands factor levels", {
  expect_identical(parse_terms("a"), "a")
  expect_identical(parse_terms(c("a", "g [b,c]")), c("a", "gb", "gc"))
})

test_that("parse_terms() expands levels of interaction terms", {
  expect_identical(parse_terms("g [b,c]:h [x]"), c("gb:hx", "gc:hx"))
  expect_identical(parse_terms("g [b,c]:h [x,y]"), c("gb:hx", "gc:hx", "gb:hy", "gc:hy"))
  expect_identical(parse_terms("g [b]:num"), "gb:num")
  expect_identical(parse_terms(c("z", "g [b]:h [x]", "k [1]")), c("z", "k1", "gb:hx"))
})

test_that("plot_models() removes interaction terms by level", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am)
  m <- lm(mpg ~ cyl * am, data = d)
  term_levels <- function(...) {
    levels(suppressWarnings(plot_models(m, ...), classes = "lifecycle_warning_deprecated")$data$term)
  }

  expect_setequal(term_levels(), c("cyl6", "cyl8", "am1", "cyl6:am1", "cyl8:am1"))
  expect_setequal(term_levels(rm.terms = "cyl [6]:am [1]"), c("cyl6", "cyl8", "am1", "cyl8:am1"))
  expect_setequal(term_levels(rm.terms = "cyl [6,8]:am [1]"), c("cyl6", "cyl8", "am1"))
})
