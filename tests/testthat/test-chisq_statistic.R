skip_on_cran()

# for these models, `insight::get_df()` returns the degrees of freedom of the
# chi-squared statistic. Confidence intervals are based on the normal distribution
crit <- stats::qnorm(0.975)

test_that("confidence intervals, coxph with frailty and splines", {
  skip_if_not_installed("survival")
  lung <- survival::lung
  lung <- lung[stats::complete.cases(lung[c("time", "status", "age", "inst")]), ]
  models <- list(
    survival::coxph(
      survival::Surv(time, status) ~ age + frailty(inst),
      data = lung
    ),
    survival::coxph(survival::Surv(time, status) ~ pspline(age), data = lung)
  )
  for (m in models) {
    out <- ggpredict(m, "age [50,70]", verbose = FALSE)
    pr <- stats::predict(
      m,
      newdata = data_grid(m, "age [50,70]"),
      type = "lp",
      se.fit = TRUE
    )
    expect_equal(out$predicted, exp(unname(pr$fit)), tolerance = 1e-5)
    expect_equal(out$conf.low, exp(unname(pr$fit - crit * pr$se.fit)), tolerance = 1e-5)
    expect_equal(out$conf.high, exp(unname(pr$fit + crit * pr$se.fit)), tolerance = 1e-5)
  }
})

test_that("confidence intervals, logistf and vgam", {
  set.seed(123)
  d <- data.frame(x = rnorm(200))
  d$y <- rbinom(200, 1, plogis(0.3 + 0.5 * d$x))

  if (requireNamespace("logistf", quietly = TRUE) && requireNamespace("marginaleffects", quietly = TRUE)) {
    m <- logistf::logistf(y ~ x, data = d)
    out <- predict_response(m, "x [0,1]", margin = "empirical", verbose = FALSE)
    expect_equal(out$conf.high - out$predicted, crit * out$std.error, tolerance = 1e-5)
  }

  skip_if_not_installed("VGAM")
  m <- VGAM::vgam(y ~ x, family = VGAM::binomialff, data = d)
  out <- ggpredict(m, "x [0,1]", verbose = FALSE)
  # same model
  expected <- ggpredict(glm(y ~ x, family = binomial(), data = d), "x [0,1]")
  expect_equal(out$conf.low, expected$conf.low, tolerance = 1e-3)
  expect_equal(out$conf.high, expected$conf.high, tolerance = 1e-3)
})
