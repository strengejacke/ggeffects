skip_on_os(c("mac", "solaris"))
skip_if_not_installed("geepack")
skip_if_not_installed("emmeans")

test_that("ggpredict", {
  data(dietox, package = "geepack")

  m1 <- suppressWarnings(geepack::geeglm(
    Weight ~ Cu * Time + I(Time^2) + I(Time^3),
    data = dietox,
    id = Pig,
    family = poisson("identity"),
    corstr = "ar1"
  ))

  m2 <- suppressWarnings(geepack::geeglm(
    Weight ~ Cu * Time + I(Time^2) + I(Time^3),
    data = dietox,
    id = Pig,
    family = poisson()
  ))

  p <- ggpredict(m1, c("Cu", "Time"))
  expect_equal(p$predicted[1], 35.47711, tolerance = 1e-2)
  p <- ggemmeans(m1, c("Cu", "Time"))
  expect_equal(p$predicted[1], 35.47711, tolerance = 1e-2)
  p <- ggpredict(m2, c("Cu", "Time"))
  expect_equal(p$predicted[1], 35.63929, tolerance = 1e-2)
  p <- ggemmeans(m2, c("Cu", "Time"))
  expect_equal(p$predicted[1], 35.63929, tolerance = 1e-2)
})

test_that("confidence intervals are based on the normal distribution (#628)", {
  set.seed(123)
  d <- data.frame(x = rnorm(200), g = rep(c("a", "b"), 100), id = rep(1:50, each = 4))
  d$y <- rbinom(200, 1, plogis(0.3 + 0.5 * d$x + 0.6 * (d$g == "b")))
  m <- geepack::geeglm(y ~ x + g, id = id, data = d, family = binomial())

  # Wald intervals on the link-scale
  X <- cbind(1, 0:1, 0)
  eta <- drop(X %*% coef(m))
  se <- sqrt(rowSums((X %*% vcov(m)) * X))
  out <- ggpredict(m, "x [0,1]", condition = c(g = "a"))
  expect_equal(out$std.error, se, tolerance = 1e-6)
  expect_equal(out$conf.low, plogis(eta - qnorm(0.975) * se), tolerance = 1e-6)
  expect_equal(out$conf.high, plogis(eta + qnorm(0.975) * se), tolerance = 1e-6)

  pooled <- pool_predictions(list(out, out, out))
  expect_equal(pooled$conf.low, out$conf.low, tolerance = 1e-6)

  skip_if_not_installed("marginaleffects")
  out <- predict_response(m, "g", margin = "empirical")
  expect_equal(out$conf.high - out$conf.low, 2 * qnorm(0.975) * out$std.error, tolerance = 1e-6)
})
