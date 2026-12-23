skip_on_cran()

test_that("as.data.frame() can return standard errors on the response scale", {
  set.seed(1)
  d <- data.frame(x1 = runif(200, 0, 10), x2 = runif(200, 0, 10))
  d$y <- rbinom(200, 1, plogis(0.5 + 0.1 * d$x1 - 0.2 * d$x2))
  fit <- glm(y ~ x1 + x2, data = d, family = binomial())
  out <- ggpredict(fit, "x1 [4,5,6]")

  # default is unchanged: link-scale standard errors
  link_se <- predict(fit, newdata = data.frame(x1 = 4:6, x2 = mean(d$x2)), se.fit = TRUE)$se.fit
  expect_equal(as.data.frame(out)$std.error, unname(link_se), tolerance = 1e-6)
  expect_identical(as.data.frame(out, se_scale = "link"), as.data.frame(out))

  # reference: delta method as implemented in predict.glm(type = "response")
  ref <- predict(
    fit,
    newdata = data.frame(x1 = 4:6, x2 = mean(d$x2)),
    type = "response", se.fit = TRUE
  )$se.fit
  resp <- as.data.frame(out, se_scale = "response")
  expect_equal(resp$std.error, unname(ref), tolerance = 1e-4)
  # predictions and intervals are not changed
  expect_equal(resp$predicted, as.data.frame(out)$predicted)
  expect_equal(resp$conf.low, as.data.frame(out)$conf.low)
})

test_that("response-scale standard errors equal link-scale ones for linear models", {
  fit <- lm(mpg ~ wt, data = mtcars)
  out <- ggpredict(fit, "wt [2, 3]")
  expect_equal(
    as.data.frame(out, se_scale = "response")$std.error,
    as.data.frame(out)$std.error,
    tolerance = 1e-6
  )
})

test_that("response-scale standard errors apply the derivative of back-transformed responses", {
  set.seed(2)
  d <- data.frame(x1 = runif(150, 0, 10))
  d$y <- exp(1 + 0.15 * d$x1 + rnorm(150, sd = 0.3))
  fit <- lm(log(y) ~ x1, data = d)
  out <- ggpredict(fit, "x1 [2, 8]")
  pr <- predict(fit, newdata = data.frame(x1 = c(2, 8)), se.fit = TRUE)

  # predictions are on the y scale, default standard errors on the log scale
  expect_equal(out$predicted, exp(unname(pr$fit)), tolerance = 1e-6)
  expect_equal(as.data.frame(out)$std.error, unname(pr$se.fit), tolerance = 1e-6)

  # delta method: se(exp(z)) = exp(z) * se(z)
  expect_equal(
    as.data.frame(out, se_scale = "response")$std.error,
    unname(exp(pr$fit) * pr$se.fit),
    tolerance = 1e-4
  )

  # without back-transformation, predictions and standard errors share a scale
  out2 <- ggpredict(fit, "x1 [2, 8]", back_transform = FALSE)
  expect_equal(
    as.data.frame(out2, se_scale = "response")$std.error,
    unname(pr$se.fit),
    tolerance = 1e-6
  )
})

test_that("response-scale standard errors combine link and response transformation", {
  set.seed(3)
  d <- data.frame(x1 = runif(150, 0, 10))
  d$y <- exp(1 + 0.15 * d$x1 + rnorm(150, sd = 0.3))
  fit <- glm(log(y) ~ x1, data = d, family = gaussian("log"))
  out <- ggpredict(fit, "x1 [2, 8]")
  pr <- predict(fit, newdata = data.frame(x1 = c(2, 8)), type = "response", se.fit = TRUE)
  # chain rule: d exp(mu) / d eta = exp(mu) * mu
  expect_equal(
    as.data.frame(out, se_scale = "response")$std.error,
    unname(exp(pr$fit) * pr$se.fit),
    tolerance = 1e-4
  )
})

test_that("response-scale standard errors for averaged and simulated predictions", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  set.seed(1)
  d <- data.frame(x1 = runif(300, 0, 10), g = factor(rep(1:30, each = 10)))
  d$y <- rbinom(300, 1, plogis(0.5 - 0.2 * d$x1 + rnorm(30)[d$g]))
  fit <- lme4::glmer(y ~ x1 + (1 | g), data = d, family = binomial())
  # standard errors are on the response scale, so they are not transformed
  out <- predict_response(fit, "x1 [2,8]", margin = "empirical", verbose = FALSE)
  expected <- marginaleffects::avg_predictions(fit, variables = list(x1 = c(2, 8)), type = "response")
  resp <- as.data.frame(out, se_scale = "response")
  expect_equal(resp$std.error, expected$std.error, tolerance = 1e-3)
  expect_identical(resp$std.error, as.data.frame(out)$std.error)

  # delta method for other predictions of the same model
  out <- ggpredict(fit, "x1 [2,8]", verbose = FALSE)
  p <- out$predicted
  expect_equal(as.data.frame(out, se_scale = "response")$std.error, p * (1 - p) * out$std.error, tolerance = 1e-4)

  # models with standard errors on the response scale by default
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  fit <- ordinal::clmm(rating ~ temp + (1 | judge), data = wine)
  out <- ggpredict(fit, "temp")
  expect_equal(as.data.frame(out, se_scale = "response")$std.error, out$std.error, tolerance = 1e-6)
})

test_that("response-scale standard errors for averaged predictions and transformed response", {
  skip_if_not_installed("marginaleffects")
  set.seed(2)
  d <- data.frame(x1 = runif(150, 0, 10), x2 = rnorm(150))
  d$y <- exp(1 + 0.15 * d$x1 + 0.2 * d$x2 + rnorm(150, sd = 0.3))
  fit <- lm(log(y) ~ x1 + x2, data = d)
  out <- predict_response(fit, "x1 [2,8]", margin = "empirical", back_transform = TRUE)
  expected <- marginaleffects::avg_predictions(fit, variables = list(x1 = c(2, 8)))
  expect_equal(out$predicted, exp(expected$estimate), tolerance = 1e-5)
  resp <- as.data.frame(out, se_scale = "response")
  expect_equal(resp$std.error, exp(expected$estimate) * expected$std.error, tolerance = 1e-4)
})

test_that("subsets keep the untransformed predictions of their rows", {
  set.seed(2)
  d <- data.frame(x1 = runif(150, 0, 10))
  d$y <- exp(1 + 0.15 * d$x1 + rnorm(150, sd = 0.3))
  fit <- lm(log(y) ~ x1, data = d)
  out <- ggpredict(fit, "x1 [2,5,8]")
  expected <- as.data.frame(out, se_scale = "response")
  columns <- c("x", "predicted", "std.error", "conf.low", "conf.high")
  for (rows in list(2:3, -1, out$x > 3, c("3", "2"))) {
    out2 <- as.data.frame(out[rows, ], se_scale = "response")
    expect_equal(out2[columns], expected[rows, columns], tolerance = 1e-6, ignore_attr = "is_subset")
  }
  # pooled predictions of a subset
  pooled <- pool_predictions(list(out, out))
  pooled2 <- pool_predictions(list(out[2:3, ], out[2:3, ]))
  expect_equal(pooled2$predicted, pooled$predicted[2:3], tolerance = 1e-6)
  expect_equal(pooled2$conf.low, pooled$conf.low[2:3], tolerance = 1e-6)
})

test_that("response-scale standard errors for pooled predictions of different data sets", {
  pooled <- function(fit_model) {
    pool_predictions(lapply(1:5, function(i) {
      set.seed(i)
      imputed <- mtcars
      imputed$hp[1:10] <- sample(mtcars$hp, 10)
      ggpredict(fit_model(imputed), "wt [2,3,4]")
    }))
  }
  out <- pooled(function(d) lm(log(mpg) ~ wt + hp, data = d))
  resp <- as.data.frame(out, se_scale = "response")
  expect_equal(resp$std.error, out$predicted * out$std.error, tolerance = 1e-4)

  out <- pooled(function(d) glm(am ~ wt + hp, data = d, family = binomial()))
  resp <- as.data.frame(out, se_scale = "response")
  expect_equal(resp$std.error, out$predicted * (1 - out$predicted) * out$std.error, tolerance = 1e-4)
})

test_that("response-scale standard errors with missing predictions", {
  skip_if_not_installed("emmeans")
  cars_factors <- transform(mtcars, cyl = factor(cyl), gear = factor(gear))
  out <- ggemmeans(lm(log(mpg) ~ cyl * gear, data = cars_factors), c("cyl", "gear"))
  expect_true(anyNA(out$predicted))
  resp <- as.data.frame(out, se_scale = "response")
  expect_equal(resp$std.error, out$predicted * out$std.error, tolerance = 1e-4)
})
