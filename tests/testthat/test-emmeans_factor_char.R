skip_on_os(c("mac", "solaris"))
skip_if_not_installed("emmeans")

set.seed(235)
dat <- data.frame(
  y = exp(rnorm(100)),
  z1 = c("a", "b"),
  z2 = factor(c("a", "b")),
  x = rnorm(100),
  stringsAsFactors = FALSE
)

fit_char <- lm(log(y) ~ 1 + z1 * x, dat)
fit_fac <- lm(log(y) ~ 1 + z2 * x, dat)

test_that("ggpredict, character and factor produce same results", {
  out1 <- suppressMessages(ggemmeans(fit_char, terms = "x", verbose = FALSE))
  out2 <- suppressMessages(ggemmeans(fit_fac, terms = "x", verbose = FALSE))
  expect_equal(out1$predicted, out2$predicted, ignore_attr = TRUE)
  expect_equal(
    out1$predicted,
    c(
      0.84883, 0.88773, 0.92841, 0.97096, 1.01546, 1.062, 1.11067,
      1.16157, 1.2148
    ),
    tolerance = 1e-3
  )
})

test_that("ggpredict, character and factor produce same results", {
  out3 <- ggpredict(fit_char, terms = "x", verbose = FALSE)
  out4 <- ggpredict(fit_fac, terms = "x", verbose = FALSE)
  expect_equal(out3$predicted, out4$predicted, ignore_attr = TRUE)
  expect_equal(
    out3$predicted,
    c(
      0.533, 0.61868, 0.71812, 0.83355, 0.96754, 1.12306, 1.30357,
      1.51311, 1.75632
    ),
    tolerance = 1e-3
  )
})

test_that("ggemmeans, multinom, confidence intervals on the logit scale", {
  skip_if_not_installed("nnet")
  skip_if_not_installed("emmeans")
  data(mtcars)
  m1 <- nnet::multinom(am ~ wt, data = mtcars, trace = FALSE, maxit = 1000, reltol = 1e-12)
  m2 <- glm(am ~ wt, data = mtcars, family = binomial())
  out <- ggemmeans(m1, "wt [2,3]")
  expected <- ggpredict(m2, "wt [2,3]")
  expect_equal(out$predicted[out$response.level == "1"], expected$predicted, tolerance = 1e-3)
  tcrit <- qt(0.975, insight::get_df(m1, type = "wald"))
  std_error <- out$std.error / (out$predicted * (1 - out$predicted))
  expect_equal(std_error[out$response.level == "1"], expected$std.error, tolerance = 1e-3)
  expect_equal(out$conf.low, plogis(qlogis(out$predicted) - tcrit * std_error), tolerance = 1e-4)

  # more than two response levels
  mtcars$gear <- factor(mtcars$gear)
  m3 <- nnet::multinom(gear ~ wt, data = mtcars, trace = FALSE)
  out <- ggemmeans(m3, "wt [2,3]")
  expect_identical(nrow(out), 6L)
  expect_true(all(out$conf.low > 0 & out$conf.low < out$predicted))
  expect_true(all(out$conf.high < 1 & out$conf.high > out$predicted))
})
