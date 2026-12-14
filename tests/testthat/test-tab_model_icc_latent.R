test_that("icc.latent uses the latent residual variance of logistic mixed models", {
  skip_if_not_installed("lme4")
  gm1 <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial
  )
  icc_cell <- function(...) {
    out <- suppressWarnings(tab_model(gm1, file = tempfile(fileext = ".html"), ...))
    icc_html <- regmatches(out$knitr, regexpr("(?s)ICC.{0,400}", out$knitr, perl = TRUE))
    as.numeric(regmatches(icc_html, regexpr("(?<=>)[0-9]+[.][0-9]+(?=<)", icc_html, perl = TRUE)))
  }
  v <- insight::get_variance(gm1)
  expect_identical(icc_cell(), round(v$var.random / (v$var.random + v$var.residual), 2))
  expect_identical(icc_cell(icc.latent = TRUE), round(v$var.random / (v$var.random + pi^2 / 3), 2))
})

test_that("icc.latent uses the latent residual variance of logistic, probit and cloglog models", {
  skip_if_not_installed("lme4")
  skip_on_cran()
  icc_cell <- function(model, ...) {
    out <- suppressWarnings(tab_model(model, file = tempfile(fileext = ".html"), ...))
    icc_html <- regmatches(out$knitr, regexpr("(?s)ICC.{0,400}", out$knitr, perl = TRUE))
    as.numeric(regmatches(icc_html, regexpr("(?<=>)[0-9]+[.][0-9]+(?=<)", icc_html, perl = TRUE)))
  }
  links <- list(logit = pi^2 / 3, probit = 1, cloglog = pi^2 / 6)
  for (lnk in names(links)) {
    m <- suppressWarnings(lme4::glmer(
      cbind(incidence, size - incidence) ~ period + (1 | herd),
      data = lme4::cbpp,
      family = binomial(link = lnk)
    ))
    v <- insight::get_variance(m)
    expect_identical(
      icc_cell(m, icc.latent = TRUE),
      round(v$var.random / (v$var.random + links[[lnk]]), 2),
      info = lnk
    )
    expect_identical(
      icc_cell(m),
      round(v$var.random / (v$var.random + v$var.residual), 2),
      info = lnk
    )
  }
})

test_that("icc.latent warns for non-binomial models", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_warning(
    tab_model(m, icc.latent = TRUE, file = tempfile(fileext = ".html")),
    "only used for binomial"
  )
})
