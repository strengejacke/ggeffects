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

test_that("ggpredict, vcov and prediction intervals", {
  m2 <- survival::coxph(survival::Surv(time, status) ~ age + ph.ecog + strata(sex), data = lung2)
  columns <- c("predicted", "std.error", "conf.low", "conf.high")
  for (m in list(m1, m2)) {
    out <- as.data.frame(ggpredict(m, "age [50,75]"))
    expect_equal(as.data.frame(ggpredict(m, "age [50,75]", vcov = vcov(m)))[columns], out[columns], tolerance = 1e-6)
    out2 <- ggpredict(m, "age [50,75]", vcov = 4 * vcov(m))
    expect_equal(out2$std.error, 2 * out$std.error, tolerance = 1e-6)
    expect_equal(out2$conf.high, exp(log(out$predicted) + 2 * qnorm(0.975) * out$std.error), tolerance = 1e-6)
    out3 <- ggpredict(m, "age [50,75]", interval = "prediction")
    expect_equal(as.data.frame(out3)[columns], out[columns], tolerance = 1e-6)
  }
})

test_that("ggpredict and ggemmeans, vcov with other order or size, and prediction intervals", {
  V <- vcov(m1)
  out <- ggpredict(m1, "age [50,75]", vcov = V)
  expect_equal(ggpredict(m1, "age [50,75]", vcov = V[4:1, 4:1])$std.error, out$std.error, tolerance = 1e-6)
  rownames(V) <- NULL
  expect_equal(ggpredict(m1, "age [50,75]", vcov = V)$std.error, out$std.error, tolerance = 1e-6)
  # predictions without intervals if the matrix has another size
  expect_message(out2 <- ggpredict(m1, "age [50,75]", vcov = V[1:2, 1:2]), regex = "Could not compute")
  expect_equal(out2$predicted, out$predicted, tolerance = 1e-6)
  expect_null(out2$conf.low)
  # predictions without intervals consider the offset
  lung_offset <- transform(lung2, risk = seq_along(age) / 100)
  m <- survival::coxph(survival::Surv(time, status) ~ age + offset(risk), data = lung_offset)
  out <- ggpredict(m, "age [50,75]", ci_level = NA)
  expect_equal(out$predicted, ggpredict(m, "age [50,75]")$predicted, tolerance = 1e-6)
  # no prediction intervals for hazard ratios
  skip_if_not_installed("emmeans")
  out1 <- ggemmeans(m1, "age [50,75]", interval = "prediction")
  expect_equal(out1$conf.low, ggemmeans(m1, "age [50,75]")$conf.low, tolerance = 1e-6)
})
