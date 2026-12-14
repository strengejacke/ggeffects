skip_on_os(c("mac", "solaris"))
skip_if_not_installed("emmeans", minimum_version = "1.5.0")
skip_if_not_installed("survival", minimum_version = "3.2.9")

data("lung2")
m1 <- survival::coxph(survival::Surv(time, status) ~ sex + age + ph.ecog, data = lung2)

test_that("ggpredict", {
  p <- ggpredict(m1, "sex")
  expect_equal(p$predicted[1], 1, tolerance = 1e-2)
  ggpredict(m1, c("sex", "age"))
})

test_that("ggemmeans", {
  p <- ggemmeans(m1, "sex")
  expect_equal(p$predicted[1], 0.7521603, tolerance = 1e-2)
  ggemmeans(m1, c("sex", "age"))
})

test_that("ggpredict", {
  p <- ggpredict(m1, "sex", type = "survival")
  expect_equal(p$predicted[1], 0.9966796, tolerance = 1e-2)
  p <- ggpredict(m1, "sex", type = "cumulative_hazard")
  expect_equal(p$predicted[1], 0.003325958, tolerance = 1e-2)
})

test_that("ggpredict", {
  # test start of time
  df1 <- data.frame(
    production = c(15, 12, 10, 9, 6, 8, 9, 5, 3, 3, 2, 1, 0, 0, 0, 0),
    Treatment_Num = c(1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4),
    Genotype = c(1, 1, 2, 2, 1, 1, 2, 2, 1, 1, 2, 2, 1, 1, 2, 2),
    Source_Salinity = c(
      "Fresh", "Fresh", "Brackish", "Brackish", "Fresh", "Fresh",
      "Brackish", "Brackish", "Fresh", "Fresh", "Brackish", "Brackish",
      "Fresh", "Fresh", "Brackish", "Brackish"
    ),
    Days_to_death = c(
      500, 500, 500, 500, 400, 350, 300, 500, 200, 202, 260,
      280, 150, 150, 160, 140
    ),
    censored = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0),
    stringsAsFactors = FALSE
  )
  m <- survival::coxph(
    survival::Surv(time = Days_to_death, event = censored) ~ Treatment_Num + Source_Salinity,
    data = df1
  )
  p <- ggpredict(m, c("Treatment_Num [all]", "Source_Salinity [all]"), type = "survival", verbose = FALSE)
  expect_equal(head(p$x, 10), c(1, 1, 1, 1, 1, 1, 1, 1, 140, 140), tolerance = 1e-2)
  expect_equal(head(p$predicted, 10), c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1), tolerance = 1e-2)

  p <- ggpredict(m, c("Treatment_Num [all]", "Source_Salinity [all]"), type = "cumulative_hazard", verbose = FALSE)
  expect_equal(head(p$x, 10), c(1, 1, 1, 1, 1, 1, 1, 1, 140, 140), tolerance = 1e-2)
  expect_equal(head(p$predicted, 10), c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0), tolerance = 1e-2)
})


test_that("Cox survival predictions keep single curves and requested confidence levels", {
  fit <- survival::coxph(survival::Surv(time, status) ~ sex, data = survival::lung)
  term <- "sex [1]"
  grid <- data_grid(fit, term)
  reference <- survival::survfit(fit, newdata = grid, conf.int = 0.9)
  prediction <- ggpredict(fit, term, type = "survival", ci_level = 0.9)
  rows <- match(reference$time, prediction$x)

  expect_equal(prediction$predicted[rows], as.vector(reference$surv))
  expect_equal(prediction$conf.low[rows], as.vector(reference$lower))
  expect_equal(prediction$conf.high[rows], as.vector(reference$upper))
  threshold <- stats::quantile(reference, probs = 0.25)$quantile
  expect_equal(prediction$x[which(prediction$predicted <= 0.75)[1]], unname(threshold))

  prediction <- ggpredict(fit, term, type = "survival", ci_level = NA)
  expect_equal(prediction$predicted[match(reference$time, prediction$x)], as.vector(reference$surv))
  expect_false("conf.low" %in% names(prediction))

  prediction <- ggpredict(fit, term, type = "cumulative_hazard")
  expect_equal(prediction$predicted[match(reference$time, prediction$x)], as.vector(reference$cumhaz))
})

test_that("Cox survival uses the requested confidence level for multiple profiles", {
  fit <- survival::coxph(survival::Surv(time, status) ~ sex, data = survival::lung)
  reference <- survival::survfit(fit, newdata = data_grid(fit, "sex"), conf.int = 0.8)
  prediction <- ggpredict(fit, "sex", type = "survival", ci_level = 0.8)

  for (i in seq_along(levels(prediction$group))) {
    profile <- prediction[prediction$group == levels(prediction$group)[i], ]
    rows <- match(reference$time, profile$x)
    expect_equal(profile$predicted[rows], unname(reference$surv[, i]))
    expect_equal(profile$conf.low[rows], unname(reference$lower[, i]))
    expect_equal(profile$conf.high[rows], unname(reference$upper[, i]))
  }
})
