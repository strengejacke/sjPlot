skip_if_not_installed("glmmTMB")

test_that("tab_model shows the glmmTMB dispersion model in its own section", {
  data(Salamanders, package = "glmmTMB")
  m1 <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ mined,
    ziformula = ~mined,
    dispformula = ~spp,
    family = glmmTMB::nbinom2,
    data = Salamanders
  ))
  m2 <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ mined + spp,
    family = glmmTMB::nbinom2,
    data = Salamanders
  ))

  html <- tab_model(m1)$page.content
  expect_identical(lengths(regmatches(html, gregexpr("Dispersion Model", html, fixed = TRUE))), 1L)
  split_html <- strsplit(html, "Zero-Inflated Model|Dispersion Model")[[1]]
  expect_length(split_html, 3)
  # dispersion terms are not listed in the count model
  expect_false(grepl("spp [PR]", split_html[1], fixed = TRUE))
  expect_true(grepl("spp [PR]", split_html[3], fixed = TRUE))
  # dispersion intercept, exponentiated
  disp <- exp(unname(glmmTMB::fixef(m1)$disp[1]))
  expect_true(grepl(sprintf("%.2f", disp), split_html[3], fixed = TRUE))

  # intercepts are not duplicated in the count model when models are combined
  html <- tab_model(m1, m2)$page.content
  split_html <- strsplit(html, "Dispersion Model", fixed = TRUE)[[1]]
  expect_length(split_html, 2)
  count_part <- strsplit(split_html[1], "Zero-Inflated Model", fixed = TRUE)[[1]][1]
  expect_identical(lengths(regmatches(count_part, gregexpr("(Intercept)", count_part, fixed = TRUE))), 1L)
})
