test_that("icc.latent uses the latent residual variance of logistic mixed models", {
  skip_if_not_installed("lme4")
  gm1 <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial
  )
  icc_cell <- function(...) {
    out <- suppressWarnings(tab_model(gm1, file = tempfile(fileext = ".html"), ...))
    row <- regmatches(out$knitr, regexpr("(?s)ICC.{0,400}", out$knitr, perl = TRUE))
    as.numeric(regmatches(row, regexpr("(?<=>)[0-9]+[.][0-9]+(?=<)", row, perl = TRUE)))
  }
  v <- insight::get_variance(gm1)
  expect_identical(icc_cell(), round(v$var.random / (v$var.random + v$var.residual), 2))
  expect_identical(icc_cell(icc.latent = TRUE), round(v$var.random / (v$var.random + pi^2 / 3), 2))
})

test_that("icc.latent warns for non-binomial models", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_warning(
    tab_model(m, icc.latent = TRUE, file = tempfile(fileext = ".html")),
    "only used for binomial"
  )
})
