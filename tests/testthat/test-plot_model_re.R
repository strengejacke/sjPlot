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

test_that("ri.group orders random intercepts by a group-level variable", {
  skip_if_not_installed("lme4")
  set.seed(42)
  d <- data.frame(id = factor(rep(1:12, each = 6)), x = rnorm(72))
  d$grp <- factor(ifelse(as.integer(d$id) %% 2 == 0, "B", "A"))
  d$y <- as.numeric(d$id) * 0.3 + rnorm(72)
  m <- lme4::lmer(y ~ x + grp + (1 | id), data = d)

  dat <- plot_model(m, type = "re", ri.group = "grp")$data
  lv <- levels(dat$term)
  g <- ifelse(as.integer(lv) %% 2 == 0, "B", "A")
  # all levels of one group are adjacent
  expect_equal(sum(diff(as.integer(factor(g))) != 0), 1)
  # first level of grp (A) is plotted at the top, i.e. last factor levels
  expect_identical(g[length(g)], "A")

  dat2 <- plot_model(m, type = "re", ri.group = "grp", sort.est = TRUE)$data
  lv2 <- levels(dat2$term)
  for (k in c("A", "B")) {
    est <- dat2$estimate[match(lv2, as.character(dat2$term))][ifelse(as.integer(lv2) %% 2 == 0, "B", "A") == k]
    expect_false(is.unsorted(est))
  }

  expect_warning(plot_model(m, type = "re", ri.group = "nonexistent"), "ri.group")
})
