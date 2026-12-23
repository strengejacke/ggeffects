skip_on_os(c("mac", "solaris"))
skip_if_not_installed("mice", minimum_version = "3.20.0")
skip_if_not_installed("emmeans")

test_that("ggeffects, pool predictions with transformed response", {
  data("nhanes2", package = "mice")
  set.seed(123)
  imp <- mice::mice(nhanes2, printFlag = FALSE)
  predictions <- lapply(1:5, function(i) {
    m <- lm(log(bmi) ~ age + hyp + chl, data = mice::complete(imp, action = i))
    ggemmeans(m, "age", back_transform = TRUE, verbose = FALSE)
  })
  expect_message({
    pool_pre <- pool_predictions(predictions)
  })
  expect_equal(
    pool_pre$predicted,
    c(29.21163, 25.26198, 23.42827),
    tolerance = 1e-3
  )
  expect_equal(
    pool_pre$conf.low,
    c(25.41785, 22.66438, 20.6949),
    tolerance = 1e-3
  )
})

test_that("pool_predictions correctly computes Barnard-Rubin degrees of freedom (#679)", {
  skip_if_not_installed("mice", minimum_version = "3.20.0")

  data("nhanes2", package = "mice")
  set.seed(123)
  imp <- mice::mice(nhanes2, m = 5, printFlag = FALSE)

  predictions <- lapply(1:5, function(i) {
    m <- lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
    predict_response(m, "age")
  })

  pooled <- pool_predictions(predictions)

  # Manual calculation per Barnard & Rubin (1999) for row 1
  m_imp <- length(predictions)
  dof_com <- attributes(predictions[[1]])$df
  preds_row1 <- vapply(predictions, function(x) x$predicted[1], numeric(1))
  ses_row1 <- vapply(predictions, function(x) x$std.error[1], numeric(1))

  ubar_1 <- mean(ses_row1^2)
  b_1 <- stats::var(preds_row1)
  t_1 <- ubar_1 + (1 + 1 / m_imp) * b_1

  lambda_1 <- (1 + 1 / m_imp) * b_1 / t_1
  df_old_1 <- (m_imp - 1) / lambda_1^2
  df_obs_1 <- ((dof_com + 1) / (dof_com + 3)) * dof_com * (1 - lambda_1)
  expected_df_1 <- (df_old_1 * df_obs_1) / (df_old_1 + df_obs_1)

  expected_ci_low_1 <- mean(preds_row1) -
    stats::qt(0.975, df = expected_df_1) * sqrt(t_1)
  expected_ci_high_1 <- mean(preds_row1) +
    stats::qt(0.975, df = expected_df_1) * sqrt(t_1)

  expect_equal(pooled$predicted[1], mean(preds_row1), tolerance = 1e-5)
  expect_equal(pooled$std.error[1], sqrt(t_1), tolerance = 1e-5)
  expect_equal(pooled$conf.low[1], expected_ci_low_1, tolerance = 1e-5)
  expect_equal(pooled$conf.high[1], expected_ci_high_1, tolerance = 1e-5)
})

test_that("pool_predictions converts standard errors to the link-scale", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  data(cbpp, package = "lme4")
  models <- lapply(0:2, function(i) {
    cbpp$incidence <- pmin(cbpp$incidence + (seq_len(nrow(cbpp)) %% 7 < i), cbpp$size)
    lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd), data = cbpp, family = binomial())
  })
  # standard errors for `margin = "empirical"` are on the response scale
  predictions <- lapply(models, function(model) {
    predict_response(model, "period", margin = "empirical", ci_level = 0.8, verbose = FALSE)
  })
  expect_identical(attributes(predictions[[1]])$standard_error_scale, "response")
  pooled <- pool_predictions(predictions)
  expect_identical(attributes(pooled)$standard_error_scale, "link")
  for (i in 1:4) {
    predicted <- vapply(predictions, function(x) x$predicted[i], numeric(1))
    std_error <- vapply(predictions, function(x) x$std.error[i], numeric(1))
    reference <- mice::pool.scalar(stats::qlogis(predicted), (std_error / (predicted * (1 - predicted)))^2)
    expect_equal(pooled$predicted[i], stats::plogis(reference$qbar), tolerance = 1e-5)
    expect_equal(pooled$std.error[i], sqrt(reference$t), tolerance = 1e-5)
    expect_equal(
      pooled$conf.low[i],
      stats::plogis(reference$qbar - stats::qnorm(0.9) * sqrt(reference$t)),
      tolerance = 1e-5
    )
  }

  # link-scale standard errors are not converted
  out <- predict_response(models[[1]], "period", verbose = FALSE)
  expect_identical(attributes(out)$standard_error_scale, "link")
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$conf.low, out$conf.low, tolerance = 1e-4)
  expect_equal(pooled$conf.high, out$conf.high, tolerance = 1e-4)
})

test_that("pool_predictions with transformed response and standard errors on the response scale", {
  skip_if_not_installed("betareg")
  skip_if_not_installed("marginaleffects")
  data("GasolineYield", package = "betareg")
  GasolineYield$percent <- 100 * GasolineYield$yield
  m1 <- betareg::betareg(yield ~ temp, data = GasolineYield)
  m2 <- betareg::betareg(I(percent / 100) ~ temp, data = GasolineYield)
  pool <- function(model) {
    out <- predict_response(model, "temp [250,350]", margin = "empirical", verbose = FALSE)
    expect_identical(attributes(out)$standard_error_scale, "response")
    pool_predictions(list(out, out, out))
  }
  expected <- pool(m1)
  # same as intervals of a single prediction, which are computed on the link-scale
  single <- ggpredict(m1, "temp [250,350]", verbose = FALSE)
  expect_equal(expected$conf.low, single$conf.low, tolerance = 1e-2)
  expect_equal(expected$conf.high, single$conf.high, tolerance = 1e-2)
  expect_message({
    pooled <- pool(m2)
  })
  expect_equal(pooled$conf.low, 100 * expected$conf.low, tolerance = 1e-4)
  expect_equal(pooled$conf.high, 100 * expected$conf.high, tolerance = 1e-4)
})

test_that("pool_predictions uses the link function of the predictions", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("survival")
  skip_if_not_installed("marginaleffects")
  data("Salamanders", package = "glmmTMB")
  m <- glmmTMB::glmmTMB(count ~ mined + (1 | site), ziformula = ~mined, family = poisson(), data = Salamanders)

  # zero-inflation probabilities are pooled on the logit scale
  out <- ggpredict(m, "mined", type = "zi_prob", verbose = FALSE)
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$conf.low, out$conf.low, tolerance = 1e-4)
  expect_equal(pooled$conf.high, out$conf.high, tolerance = 1e-4)
  out <- predict_response(m, "mined", type = "zi_prob", margin = "empirical", verbose = FALSE)
  pooled <- pool_predictions(list(out, out, out))
  std_error <- out$std.error / (out$predicted * (1 - out$predicted))
  conf_high <- stats::plogis(stats::qlogis(out$predicted) + stats::qnorm(0.975) * std_error)
  expect_equal(pooled$conf.high, conf_high, tolerance = 1e-4)

  # simulated standard errors are on the response scale
  set.seed(123)
  out <- ggpredict(m, "mined", type = "zero_inflated", verbose = FALSE)
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$std.error, out$std.error / out$predicted, tolerance = 1e-4)

  # quantiles of survival times have standard errors on the response scale
  data(lung2)
  m <- survival::survreg(survival::Surv(time, status) ~ age, data = lung2)
  out <- ggpredict(m, "age [50,75]", type = "quantile", p = 0.5, verbose = FALSE)
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$predicted, out$predicted, tolerance = 1e-4)
  expect_equal(pooled$std.error, out$std.error / out$predicted, tolerance = 1e-4)

  # hazard ratios are pooled on the log scale
  m <- survival::coxph(survival::Surv(time, status) ~ sex + age, data = lung2)
  out <- ggpredict(m, "age [50,75]")
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$predicted, out$predicted, tolerance = 1e-4)
  expect_equal(pooled$conf.high, out$conf.high, tolerance = 1e-4)

  # models without zero-inflation ignore the type of prediction
  m <- stats::glm(count ~ mined, family = poisson(), data = Salamanders)
  out <- ggpredict(m, "mined", type = "zi_prob", verbose = FALSE)
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$conf.low, out$conf.low, tolerance = 1e-4)
})

test_that("pool_predictions CIs do not inflate with large between-level variance (#679)", {
  # Simulate two nearly identical imputations for a binary predictor with a huge effect.
  # Under the old bug, nrow = 2 (m = 2) and huge var(predicted) across levels
  # caused artificially massive CIs.
  set.seed(42)
  d1 <- data.frame(
    x = factor(rep(c("A", "B"), each = 50)),
    y = c(rnorm(50, mean = 0, sd = 1), rnorm(50, mean = 100, sd = 1))
  )
  d2 <- d1
  d2$y <- d2$y + rnorm(100, mean = 0, sd = 0.001)

  p1 <- predict_response(lm(y ~ x, data = d1), "x")
  p2 <- predict_response(lm(y ~ x, data = d2), "x")

  pooled <- pool_predictions(list(p1, p2))

  # Since between-imputation variance is near zero, pooled CIs should closely
  # match the single-model CIs
  expect_equal(pooled$conf.low, p1$conf.low, tolerance = 1e-2)
  expect_equal(pooled$conf.high, p1$conf.high, tolerance = 1e-2)
})

test_that("pool_comparisons correctly computes and applies pooled_df (#679)", {
  skip_if_not_installed("mice", minimum_version = "3.20.0")

  data("nhanes2", package = "mice")
  set.seed(123)
  imp <- mice::mice(nhanes2, m = 5, printFlag = FALSE)

  comparisons <- lapply(1:5, function(i) {
    m <- lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
    test_predictions(m, "age")
  })

  pooled_comp <- pool_comparisons(comparisons)

  # Manual check for first contrast row
  m_imp <- length(comparisons)
  dof_com <- attributes(comparisons[[1]])$df
  comp_row1 <- vapply(comparisons, function(x) x$Contrast[1], numeric(1))
  se_row1 <- vapply(
    comparisons,
    function(x) attributes(x)$standard_error[1],
    numeric(1)
  )

  ubar_1 <- mean(se_row1^2)
  b_1 <- stats::var(comp_row1)
  t_1 <- ubar_1 + (1 + 1 / m_imp) * b_1

  lambda_1 <- (1 + 1 / m_imp) * b_1 / t_1
  df_old_1 <- (m_imp - 1) / lambda_1^2
  df_obs_1 <- ((dof_com + 1) / (dof_com + 3)) * dof_com * (1 - lambda_1)
  expected_df_1 <- (df_old_1 * df_obs_1) / (df_old_1 + df_obs_1)

  expected_ci_low_1 <- mean(comp_row1) -
    stats::qt(0.975, df = expected_df_1) * sqrt(t_1)
  expected_ci_high_1 <- mean(comp_row1) +
    stats::qt(0.975, df = expected_df_1) * sqrt(t_1)

  expect_equal(pooled_comp$Contrast[1], mean(comp_row1), tolerance = 1e-5)
  expect_equal(pooled_comp$conf.low[1], expected_ci_low_1, tolerance = 1e-5)
  expect_equal(pooled_comp$conf.high[1], expected_ci_high_1, tolerance = 1e-5)
})

test_that("pool_predictions, scale of the standard errors from ggemmeans() and clmm models", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("betareg")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  skip_if_not_installed("pscl")
  # Without variation between imputations, pooling returns the predictions, and
  # intervals from standard errors that were converted to the link scale
  expect_pooled <- function(out, link = "logit") {
    expect_identical(attributes(out)$standard_error_scale, "response")
    pooled <- suppressMessages(pool_predictions(list(out, out, out)))
    link <- stats::make.link(link)
    eta <- link$linkfun(out$predicted)
    std_error <- out$std.error / link$mu.eta(eta)
    tcrit <- stats::qt(0.975, attributes(out)$df)
    expect_equal(pooled$predicted, out$predicted, tolerance = 1e-4)
    # pooling slightly reduces the degrees of freedom
    expect_equal(pooled$conf.low, link$linkinv(eta - tcrit * std_error), tolerance = 0.01)
    expect_equal(pooled$conf.high, link$linkinv(eta + tcrit * std_error), tolerance = 0.01)
  }
  data("GasolineYield", package = "betareg")
  m <- betareg::betareg(yield ~ temp, data = GasolineYield)
  expect_pooled(ggemmeans(m, "temp [250,350]"))

  data("wine", package = "ordinal")
  m <- ordinal::clm(rating ~ temp, data = wine, link = "probit")
  expect_pooled(ggemmeans(m, "temp"), "probit")
  m <- ordinal::clmm(rating ~ temp + (1 | judge), data = wine)
  expect_pooled(ggemmeans(m, "temp"))
  expect_pooled(ggpredict(m, "temp"))
  m <- MASS::polr(rating ~ temp, data = wine, Hess = TRUE)
  expect_pooled(ggemmeans(m, "temp"))
  # predictions on the latent scale are not transformed
  out <- ggemmeans(m, "temp", latent = TRUE)
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$predicted, out$predicted, tolerance = 1e-4)
  expect_equal(pooled$conf.low, out$conf.low, tolerance = 0.02)

  # two and more response levels
  data(mtcars)
  m <- nnet::multinom(am ~ wt, data = mtcars, trace = FALSE)
  expect_pooled(ggemmeans(m, "wt [2,3]"))
  expect_null(ggemmeans(m, "wt [2,3]", ci_level = NA)$conf.low)
  m <- nnet::multinom(gear ~ wt, data = mtcars, trace = FALSE)
  expect_pooled(ggemmeans(m, "wt [2,3]"))
  expect_null(ggemmeans(m, "wt [2,3]", ci_level = NA)$conf.low)

  data("bioChemists", package = "pscl")
  m <- pscl::zeroinfl(art ~ fem, data = bioChemists)
  expect_pooled(ggemmeans(m, "fem"), "log")
  expect_pooled(ggemmeans(m, "fem", type = "zi_prob"))
  m <- pscl::hurdle(art ~ fem, data = bioChemists)
  expect_pooled(ggemmeans(m, "fem"), "log")
  expect_identical(attributes(ggpredict(m, "fem", type = "zi_prob", verbose = FALSE))$link_function(2), log(2))
})

test_that("pool_predictions, scale of the standard errors from ggpredict()", {
  # Without variation between imputations, pooling returns the intervals of the
  # predictions, except for slightly reduced degrees of freedom
  expect_pooled <- function(out, scale, tolerance = 0.01) {
    expect_identical(attributes(out)$standard_error_scale, scale)
    pooled <- suppressMessages(pool_predictions(list(out, out, out)))
    expect_equal(pooled$conf.low, out$conf.low, tolerance = tolerance)
    expect_equal(pooled$conf.high, out$conf.high, tolerance = tolerance)
  }
  skip_if_not_installed("pscl")
  data("bioChemists", package = "pscl")
  m <- pscl::zeroinfl(art ~ fem, data = bioChemists)
  expect_pooled(ggpredict(m, "fem", type = "zero_inflated_random", verbose = FALSE), "link")

  skip_if_not_installed("mclogit")
  data("Transport", package = "mclogit")
  m <- suppressMessages(mclogit::mclogit(cbind(resp, suburb) ~ distance + cost, data = Transport, trace = FALSE))
  expect_pooled(ggpredict(m, "distance [1,4]", verbose = FALSE), "response")

  skip_if_not_installed("GLMMadaptive")
  data("Salamanders", package = "glmmTMB")
  m <- GLMMadaptive::mixed_model(
    count ~ mined + sample,
    random = ~ 1 | site,
    zi_fixed = ~mined,
    data = Salamanders,
    family = GLMMadaptive::zi.poisson()
  )
  set.seed(123)
  # limits of these predictions are symmetric on the response scale
  out <- ggpredict(m, "sample [1,2,3]", verbose = FALSE)
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$std.error, out$std.error / out$predicted, tolerance = 1e-4)
  out <- ggpredict(m, "sample [1,2,3]", type = "random", condition = c(count = 5), verbose = FALSE)
  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$std.error, out$std.error / out$predicted, tolerance = 1e-4)
  expect_identical(attributes(ggpredict(m, "mined", type = "zi_prob", verbose = FALSE))$standard_error_scale, "link")

  skip_if_not_installed("VGAM")
  data("wine", package = "ordinal")
  m <- VGAM::vglm(rating ~ temp, VGAM::cratio(link = "probitlink", parallel = TRUE), data = wine)
  expect_pooled(ggpredict(m, "temp", verbose = FALSE), "link")
})
