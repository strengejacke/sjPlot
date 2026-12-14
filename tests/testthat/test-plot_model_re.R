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

test_that("group.terms groups random effects of type = 're'", {
  skip_if_not_installed("lme4")
  model <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  groups <- rep(c("a", "b", "c"), each = 6)

  p <- suppressWarnings(
    plot_model(model, type = "re", group.terms = groups),
    classes = "lifecycle_warning_deprecated"
  )
  expect_s3_class(p, "ggplot")
  expect_identical(sort(unique(p$data$group)), c("a", "b", "c"))
  expect_identical(
    as.character(p$data$group[match(rownames(lme4::ranef(model)$Subject), p$data$term)]),
    groups
  )

  p <- expect_warning(
    suppressWarnings(
      plot_model(model, type = "re", group.terms = c(1, 2, 3)),
      classes = "lifecycle_warning_deprecated"
    ),
    "group.terms",
    fixed = TRUE
  )
  expect_true(all(p$data$group %in% c("pos", "neg")))
})
