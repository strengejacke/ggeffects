skip_on_os(c("mac", "solaris"))

test_that("typical", {
  data(iris)
  mtyp <- lm(Sepal.Width ~ Sepal.Length + Petal.Length + Species, data = iris)
  out1 <- ggpredict(mtyp, "Sepal.Length")
  expect_equal(
    out1$predicted,
    c(
      3.0269, 3.10224, 3.17759, 3.25293, 3.32827, 3.40361, 3.47896,
      3.5543, 3.62964, 3.70499, 3.78033, 3.85567, 3.93101, 4.00636,
      4.0817, 4.15704, 4.23239, 4.30773, 4.38307
    ),
    tolerance = 1e-4
  )
  out2 <- ggpredict(mtyp, "Sepal.Length", typical = "median")
  expect_equal(
    out2$predicted,
    c(
      3.00177, 3.07711, 3.15246, 3.2278, 3.30314, 3.37848, 3.45383,
      3.52917, 3.60451, 3.67985, 3.7552, 3.83054, 3.90588, 3.98123,
      4.05657, 4.13191, 4.20725, 4.2826, 4.35794
    ),
    tolerance = 1e-4
  )
  out3 <- ggpredict(mtyp, "Sepal.Length", typical = "mode")
  expect_equal(
    out3$predicted,
    c(
      3.127, 3.20234, 3.27769, 3.35303, 3.42837, 3.50371, 3.57906,
      3.6544, 3.72974, 3.80509, 3.88043, 3.95577, 4.03111, 4.10646,
      4.1818, 4.25714, 4.33248, 4.40783, 4.48317
    ),
    tolerance = 1e-4
  )
  out4 <- ggpredict(mtyp, "Sepal.Length", typical = "weighted.mean")
  expect_equal(out1$predicted, out4$predicted, tolerance = 1e-4)
  out5 <- ggpredict(mtyp, "Sepal.Length", typical = c(numeric = "median", factor = "mode"))
  expect_equal(
    out5$predicted,
    c(
      3.00177, 3.07711, 3.15246, 3.2278, 3.30314, 3.37848, 3.45383,
      3.52917, 3.60451, 3.67985, 3.7552, 3.83054, 3.90588, 3.98123,
      4.05657, 4.13191, 4.20725, 4.2826, 4.35794
    ),
    tolerance = 1e-4
  )
  data(iris)
  set.seed(123)
  iris$f <- as.factor(sample(c("a", "b", "c"), 150, replace = TRUE))
  mtyp2 <- lm(Sepal.Width ~ Sepal.Length + Petal.Length + f, data = iris)
  out6 <- ggpredict(mtyp2, "Sepal.Length", typical = "median")
  out7 <- ggpredict(mtyp2, "Sepal.Length", typical = c(numeric = "median", factor = "mode"))
  expect_false(identical(out6$predicted, out7$predicted))
})

test_that("typical, named functions with integer predictors", {
  set.seed(123)
  d <- data.frame(y = rnorm(60), f = factor(rep(c("a", "b", "c"), 20)), int = rpois(60, 5))
  expect_type(d$int, "integer")
  m <- lm(y ~ f + int, d)
  predict_at <- function(int) unname(predict(m, data.frame(f = levels(d$f), int = int)))
  out <- predict_response(m, "f", margin = "mean_mode")
  expect_equal(out$predicted, predict_at(mean(d$int)), tolerance = 1e-5)
  out <- ggpredict(m, "f", typical = c(numeric = "median", factor = "mode"))
  expect_equal(out$predicted, predict_at(median(d$int)), tolerance = 1e-5)
  out <- ggpredict(m, "f", typical = c(numeric = "mean", integer = "zero"))
  expect_equal(out$predicted, predict_at(0), tolerance = 1e-5)
})

test_that("typical, mean_mode with dates stored as integers", {
  set.seed(123)
  d <- data.frame(y = rnorm(60), f = factor(rep(c("a", "b", "c"), 20)))
  d$date <- structure(19723L + 0:59, class = "Date")
  expect_type(d$date, "integer")
  m <- lm(y ~ f + date, d)
  out <- predict_response(m, "f", margin = "mean_mode")
  expect_equal(out$predicted, predict_response(m, "f")$predicted, tolerance = 1e-5)
})

test_that("typical, mean_mode with character predictors", {
  set.seed(123)
  d <- data.frame(
    y = rnorm(60),
    yb = rbinom(60, 1, 0.5),
    f = factor(rep(c("a", "b", "c"), 20)),
    x = rnorm(60),
    ch = sample(c("u", "v"), 60, TRUE, c(0.3, 0.7)),
    g = factor(rep(1:6, each = 10)),
    stringsAsFactors = FALSE
  )
  nd <- data.frame(f = factor(levels(d$f)), x = mean(d$x), ch = "v")

  compare <- function(model, ...) {
    out <- predict_response(model, "f", margin = "mean_mode")
    pr <- predict(model, nd, se.fit = TRUE, ...)
    if (inherits(model, c("glm", "glmmTMB"))) {
      crit <- qnorm(0.975)
      linkinv <- family(model)$linkinv
    } else {
      crit <- qt(0.975, df.residual(model))
      linkinv <- identity
    }
    fit <- unname(pr$fit)
    se <- unname(pr$se.fit)
    expect_equal(out$predicted, linkinv(fit), tolerance = 1e-5)
    expect_equal(out$std.error, se, tolerance = 1e-5)
    expect_equal(out$conf.low, linkinv(fit - crit * se), tolerance = 1e-5)
    expect_equal(out$conf.high, linkinv(fit + crit * se), tolerance = 1e-5)
  }

  compare(lm(y ~ f + x + ch, d))
  compare(glm(yb ~ f + x + ch, binomial, d))

  skip_if_not_installed("glmmTMB")
  compare(glmmTMB::glmmTMB(y ~ f + x + ch + (1 | g), d), re.form = NA)
})

test_that("typical, named function for logical values", {
  # models with logical predictors are not supported by ggpredict()
  expect_identical(
    ggeffects:::.typical_value(
      c(TRUE, FALSE, TRUE),
      fun = c(numeric = "mean", factor = "mode")
    ),
    "TRUE"
  )
})
