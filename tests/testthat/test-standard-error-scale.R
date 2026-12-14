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
