skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("emmeans")
skip_if_not_installed("datawizard")
skip_if_not_installed("lme4")
skip_if_not_installed("withr")

test_that("ggpredict, bias_correction, glm", {
  set.seed(123)
  dat <- data.frame(
    outcome = rbinom(n = 100, size = 1, prob = 0.35),
    var_binom = as.factor(rbinom(n = 100, size = 1, prob = 0.2))
  )
  m1 <- glm(outcome ~ var_binom, data = dat, family = binomial(link = "logit"))
  expect_message(
    predict_response(m1, "var_binom", bias_correction = TRUE),
    regex = "Bias-correction is currently only supported"
  )

  # no change without random effects, unless `sigma` is set
  base <- predict_response(m1, "var_binom", verbose = FALSE)
  out <- suppressMessages(predict_response(m1, "var_binom", bias_correction = TRUE))
  expect_equal(out$predicted, base$predicted, tolerance = 1e-10)
  p <- base$predicted
  out <- predict_response(m1, "var_binom", bias_correction = TRUE, sigma = 1.5)
  expect_equal(out$predicted, p + 1.5^2 / 2 * p * (1 - p) * (1 - 2 * p), tolerance = 1e-6)
})

test_that("ggpredict, bias_correction, mixed", {
  set.seed(123)
  dat <- data.frame(
    outcome = rbinom(n = 100, size = 1, prob = 0.35),
    var_binom = as.factor(rbinom(n = 100, size = 1, prob = 0.2)),
    var_cont = rnorm(n = 100, mean = 10, sd = 7),
    group = sample(letters[1:4], size = 100, replace = TRUE)
  )

  dat$var_cont <- datawizard::standardize(dat$var_cont)
  m1 <- lme4::glmer(
    outcome ~ var_binom + var_cont + (1 | group),
    data = dat,
    family = binomial(link = "logit")
  )
  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      expect_message(
        {
          out1 <- predict_response(m1, "var_binom")
        },
        regex = "You are calculating"
      )
    }
  )
  out2 <- predict_response(m1, "var_binom", bias_correction = TRUE)
  out3 <- as.data.frame(emmeans::emmeans(m1, "var_binom", type = "response"))
  out4 <- as.data.frame(emmeans::emmeans(
    m1,
    "var_binom",
    type = "response",
    bias.adjust = TRUE,
    sigma = sqrt(ggeffects:::.get_bias_variance(m1))
  ))

  expect_equal(out1$predicted, out3$prob, tolerance = 1e-3)
  expect_equal(out2$predicted, out4$prob, tolerance = 1e-3)

  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      # no message when type = "random"
      expect_silent(predict_response(m1, c("var_binom", "group"), type = "random"))
    }
  )
})

test_that("ggpredict bias-corrects glmer estimates and interval endpoints once", {
  model <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial()
  )
  sigma <- 1.5
  adjust_probability <- function(p) p + sigma^2 / 2 * p * (1 - p) * (1 - 2 * p)

  base <- ggpredict(model, "period", verbose = FALSE)
  corrected <- ggpredict(model, "period", bias_correction = TRUE, sigma = sigma, verbose = FALSE)
  point_only <- ggpredict(model, "period", ci_level = NA, bias_correction = TRUE, sigma = sigma, verbose = FALSE)

  expect_equal(corrected$predicted, adjust_probability(base$predicted), tolerance = 1e-6)
  expect_equal(corrected$conf.low, adjust_probability(base$conf.low), tolerance = 1e-6)
  expect_equal(corrected$conf.high, adjust_probability(base$conf.high), tolerance = 1e-6)
  expect_true(all(corrected$conf.low <= corrected$predicted & corrected$predicted <= corrected$conf.high))
  expect_equal(point_only$predicted, corrected$predicted, tolerance = 1e-10)
})

test_that("ggpredict, bias_correction uses the random-effect variance", {
  # The distribution-specific residual variance (the former default) gives
  # a relative error of about 7% here, the random-effect variance about 2%.
  set.seed(42)
  var_re <- 0.25
  g <- factor(rep(1:200, each = 20))
  f <- factor(rep(c("A", "B"), 2000))
  eta <- 0.3 + 0.4 * (f == "B") + rnorm(200, 0, sqrt(var_re))[g]
  d <- data.frame(y = rpois(4000, exp(eta)), f = f, g = g)
  m <- suppressMessages(suppressWarnings(
    lme4::glmer(y ~ f + (1 | g), family = poisson(), data = d)
  ))
  truth <- exp(0.3 + c(0, 0.4) + var_re / 2)
  out <- predict_response(m, "f", bias_correction = TRUE, verbose = FALSE)
  expect_equal(out$predicted, truth, tolerance = 0.04)
})

skip_if_not_installed("glmmTMB")
test_that("ggpredict, bias_correction, glmmTMB", {
  data(Salamanders, package = "glmmTMB")

  m3 <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~ spp + mined,
    family = glmmTMB::truncated_poisson(),
    data = Salamanders
  )

  out1 <- as.data.frame(emmeans::emmeans(m3, "mined", type = "response"))
  out2 <- as.data.frame(emmeans::emmeans(
    m3,
    "mined",
    type = "response",
    bias.adjust = TRUE,
    sigma = sqrt(ggeffects:::.get_bias_variance(m3))
  ))
  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      expect_message(
        {
          out3 <- predict_response(m3, "mined", margin = "marginalmeans")
        },
        regex = "You are calculating"
      )
    }
  )
  out4 <- predict_response(m3, "mined", margin = "marginalmeans", bias_correction = TRUE)
  expect_equal(out1$rate, out3$predicted, tolerance = 1e-3)
  expect_equal(out2$rate, out4$predicted, tolerance = 1e-3)

  # test_predictions
  result1 <- test_predictions(out3, engine = "ggeffects")
  result2 <- test_predictions(out4, engine = "ggeffects")
  expect_equal(result1$Contrast, -1.84456, tolerance = 1e-3)
  expect_equal(result2$Contrast, -1.89361, tolerance = 1e-3)

  out5 <- predict_response(m3, "mined", verbose = FALSE)
  expect_equal(out5$predicted, c(0.93517, 2.57911), tolerance = 1e-3)
  out6 <- predict_response(m3, "mined", bias_correction = TRUE, sigma = sqrt(insight::get_variance_residual(m3)))
  expect_equal(out6$predicted, c(1.07207, 2.95666), tolerance = 1e-3)
})
