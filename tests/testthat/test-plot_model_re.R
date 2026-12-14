test_that("glmmTMB random effects use the conditional standard deviations", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")

  model <- glmmTMB::glmmTMB(
    diameter ~ (1 | plate) + (1 | sample),
    data = lme4::Penicillin
  )
  expected <- as.data.frame(glmmTMB::ranef(model, condVar = TRUE))
  plots <- suppressWarnings(
    plot_model(model, type = "re", transform = NULL),
    classes = "lifecycle_warning_deprecated"
  )
  groups <- unique(expected$grpvar)
  expect_length(plots, length(groups))

  for (j in seq_along(plots)) {
    dat <- plots[[j]]$data
    group_sd <- expected[expected$grpvar == groups[j], ]
    sd <- group_sd$condsd[match(as.character(dat$term), group_sd$grp)]
    margin <- stats::qnorm(0.975) * sd
    expect_equal(dat$estimate - dat$conf.low, margin)
    expect_equal(dat$conf.high - dat$estimate, margin)
  }
})

test_that("terms filters the random effects of plot_model(type = 're')", {
  skip_if_not_installed("lme4")

  model <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  all_terms <- plot_model(model, type = "re")
  expect_length(unique(all_terms$data$facet), 2L)

  slope <- plot_model(model, type = "re", terms = "Days")
  expect_identical(as.character(unique(slope$data$facet)), "Subject Days")
  expect_identical(nrow(slope$data), 18L)
  expected <- lme4::ranef(model)$Subject[["Days"]]
  expect_equal(sort(slope$data$estimate), sort(expected))

  expect_error(plot_model(model, type = "re", terms = "foo"), "terms")
})

test_that("terms removes grouping factors without matching random effects", {
  skip_if_not_installed("lme4")

  model <- lme4::lmer(
    diameter ~ 1 + (1 | plate) + (1 | sample),
    data = lme4::Penicillin
  )
  p <- plot_model(model, type = "re", terms = "(Intercept)")
  expect_length(p, 2L)
})
