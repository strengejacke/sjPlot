skip_if_not_installed("glmmTMB")

test_that("order.terms can reorder the zero-inflated part of tab_model", {
  data(Salamanders, package = "glmmTMB")
  m <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ mined + cover,
    ziformula = ~ mined + cover,
    family = poisson,
    data = Salamanders
  ))
  term_positions <- function(html) {
    parts <- strsplit(html, "Zero-Inflated Model", fixed = TRUE)[[1]]
    stopifnot(length(parts) == 2)
    pos <- function(x, term) regexpr(term, x, fixed = TRUE)[[1]]
    list(
      count = c(pos(parts[1], "(Intercept)"), pos(parts[1], "mined"), pos(parts[1], "cover")),
      zi = c(pos(parts[2], "(Intercept)"), pos(parts[2], "mined"), pos(parts[2], "cover"))
    )
  }

  pos <- term_positions(tab_model(m)$page.content)
  expect_identical(order(pos$count), 1:3)
  expect_identical(order(pos$zi), 1:3)

  # a vector applies to the count part only
  pos <- term_positions(tab_model(m, order.terms = c(3, 2, 1))$page.content)
  expect_identical(order(pos$count), 3:1)
  expect_identical(order(pos$zi), 1:3)

  # a list orders each part
  pos <- term_positions(tab_model(m, order.terms = list(zero_inflated = c(3, 2, 1)))$page.content)
  expect_identical(order(pos$count), 1:3)
  expect_identical(order(pos$zi), 3:1)
  pos <- term_positions(
    tab_model(m, order.terms = list(conditional = c(2, 1, 3), zero_inflated = c(3, 1, 2)))$page.content
  )
  expect_identical(order(pos$count), c(2L, 1L, 3L))
  expect_identical(order(pos$zi), c(3L, 1L, 2L))

  # wrong length gives a message and keeps the order
  expect_message(tab_model(m, order.terms = list(zero_inflated = 1:2)), "zero-inflated part")
  out <- suppressMessages(tab_model(m, order.terms = list(zero_inflated = 1:2)))
  expect_identical(order(term_positions(out$page.content)$zi), 1:3)
})
