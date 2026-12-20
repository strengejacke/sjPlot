sim_items <- function() {
  set.seed(1)
  n <- 300
  f1 <- stats::rnorm(n)
  f2 <- stats::rnorm(n)
  e <- function() stats::rnorm(n, sd = 0.5)
  data.frame(
    a1 = f1 + e(), a2 = f1 + e(), a3 = f1 + e(), a4 = f1 + e(),
    b1 = f2 + e(), b2 = f2 + e(), b3 = f2 + e(), b4 = f2 + e(),
    single = stats::rnorm(n)
  )
}

alpha_cells <- function(out) {
  regmatches(out, gregexpr("(?<=class=\"tdata centeralign cronbach\">)[^<]*", out, perl = TRUE))[[1]]
}

test_that("tab_pca shows one alpha cell per component when a component has a single item (#584)", {
  skip_if_not_installed("psych")

  dat <- sim_items()
  cells <- alpha_cells(suppressMessages(tab_pca(dat, nmbr.fctr = 3))$page.content)
  expect_length(cells, 3)
  expect_identical(sum(!nzchar(cells)), 1L)
  expected <- vapply(list(dat[1:4], dat[5:8]), performance::cronbachs_alpha, numeric(1))
  expect_identical(sort(cells[nzchar(cells)]), sort(sprintf("%.2f", expected)))

  out <- suppressMessages(tab_pca(dat, nmbr.fctr = 3, show.cronb = FALSE))$page.content
  expect_length(alpha_cells(out), 0)
})

test_that("tab_fa shows one alpha cell per factor for single-item and empty factors (#584)", {
  skip_if_not_installed("psych")

  dat <- stats::na.omit(psych::bfi[, 1:10])
  out <- suppressWarnings(suppressMessages(
    tab_fa(dat, method = "wls", rotation = "varimax", nmbr.fctr = 3)
  ))$page.content
  expect_length(alpha_cells(out), 3)

  out <- suppressWarnings(suppressMessages(
    tab_fa(sim_items(), method = "minres", rotation = "varimax", nmbr.fctr = 5)
  ))$page.content
  expect_length(alpha_cells(out), 5)
})
