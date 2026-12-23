skip_on_cran()
skip_if_not_installed("mgcv")

set.seed(123)
n <- 1000
dat <- data.frame(
  x = runif(n),
  z = runif(n),
  char = rep_len(c("c", "a", "b"), n)
)
dat$effect <- c(a = 0, b = 0.4, c = -0.3)[dat$char]
lambda <- exp(0.2 + 0.8 * dat$x + dat$effect)
# counts above zero are from a zero-truncated Poisson distribution
dat$count <- qpois(runif(n, dpois(0, lambda), 1), lambda)
dat$count[runif(n) < exp(-exp(-0.5 + 1.5 * dat$x))] <- 0
dat$y <- rnorm(n, dat$x + dat$effect, exp(-1 + dat$x))
dat$y_log <- rnorm(n, exp(dat$x + dat$effect), 0.3)

newdata <- data.frame(
  x = 0:1,
  z = mean(dat$z),
  # most frequent value, which is used if the variable is held constant
  char = factor("c", levels = c("a", "b", "c"))
)

test_that("ggpredict, zero-inflated families of mgcv", {
  skip_if_not_installed("marginaleffects")
  models <- list(
    mgcv::gam(
      list(count ~ x + z + char, ~x),
      data = dat,
      family = mgcv::ziplss()
    ),
    mgcv::gam(count ~ x + z + char, data = dat, family = mgcv::ziP())
  )
  for (m in models) {
    link <- predict(m, newdata = newdata, se.fit = TRUE)
    eta <- as.matrix(link$fit)[, 1]
    std_error <- as.matrix(link$se.fit)[, 1]
    expected <- as.numeric(predict(m, newdata = newdata, type = "response"))
    is_ziplss <- is.list(m$formula)

    # Poisson parameter
    pr <- ggpredict(m, "x [0, 1]", verbose = FALSE)
    crit <- qnorm(0.975)
    expect_equal(pr$predicted, exp(eta), tolerance = 1e-5, ignore_attr = TRUE)
    expect_equal(
      pr$conf.low,
      exp(eta - crit * std_error),
      tolerance = 1e-5,
      ignore_attr = TRUE
    )
    expect_equal(
      pr$conf.high,
      exp(eta + crit * std_error),
      tolerance = 1e-5,
      ignore_attr = TRUE
    )
    expect_equal(pr$std.error, std_error, tolerance = 1e-5, ignore_attr = TRUE)
    # functions that use the predictions need the same scale
    pooled <- pool_predictions(list(pr, pr))
    expect_equal(pooled$conf.low, pr$conf.low, tolerance = 1e-5)

    # expected counts, intervals based on the delta method
    pr <- ggpredict(m, "x [0, 1]", type = "zero_inflated", verbose = FALSE)
    reference <- suppressWarnings(marginaleffects::predictions(
      m,
      newdata = newdata,
      type = "response"
    ))
    expect_equal(pr$predicted, expected, tolerance = 1e-5)
    expect_equal(pr$std.error, reference$std.error, tolerance = 1e-3)
    expect_equal(pr$conf.low, reference$conf.low, tolerance = 1e-3)
    expect_equal(pr$conf.high, reference$conf.high, tolerance = 1e-3)

    # probability of zero counts
    pr <- ggpredict(m, "x [0, 1]", type = "zi_prob", verbose = FALSE)
    truncated_mean <- exp(eta) / (1 - exp(-exp(eta)))
    expect_equal(
      pr$predicted,
      1 - expected / truncated_mean,
      tolerance = 1e-5,
      ignore_attr = TRUE
    )
    if (is_ziplss) {
      eta <- link$fit[, 2]
      std_error <- link$se.fit[, 2]
      expect_equal(pr$conf.low, exp(-exp(eta + crit * std_error)), tolerance = 1e-5, ignore_attr = TRUE)
      expect_equal(pr$conf.high, exp(-exp(eta - crit * std_error)), tolerance = 1e-5, ignore_attr = TRUE)
      pooled <- pool_predictions(list(pr, pr))
      expect_equal(pooled$conf.low, pr$conf.low, tolerance = 1e-5)
    } else {
      # uncertainty of theta is unknown
      expect_null(pr$conf.low)
      expect_message(ggpredict(m, "x [0, 1]", type = "zi_prob"), regex = "not available")
    }
  }
})

test_that("ggpredict, zero-inflated families of mgcv, limits and fixed parameters", {
  m <- mgcv::gam(list(count ~ x, ~x), data = dat[1:30, ], family = mgcv::ziplss())
  pr1 <- ggpredict(m, "x [-1, 0]", type = "zero_inflated", verbose = FALSE)
  pr2 <- ggpredict(m, "x [-1, 0]", type = "zero_inflated_random", verbose = FALSE)
  expect_equal(pr1$predicted, pr2$predicted, tolerance = 1e-5)
  # expected counts are not negative
  expect_true(pr1$predicted[1] < qnorm(0.975) * pr1$std.error[1])
  expect_identical(pr1$conf.low[1], 0)
  # Poisson parameter is numerically zero
  pr <- ggpredict(m, "x [-5000, 0]", type = "zero_inflated", verbose = FALSE)
  expect_equal(pr$predicted[1], 0, tolerance = 1e-5)

  # probabilities have intervals if theta is not estimated
  theta <- c(-0.3, log(0.8))
  m <- mgcv::gam(count ~ x, data = dat, family = mgcv::ziP(theta = theta))
  link <- predict(m, newdata = newdata, se.fit = TRUE)
  eta <- theta[1] + 0.8 * link$fit
  std_error <- 0.8 * link$se.fit
  pr <- ggpredict(m, "x [0, 1]", type = "zi_prob")
  expect_equal(pr$predicted, exp(-exp(eta)), tolerance = 1e-5, ignore_attr = TRUE)
  expect_equal(pr$conf.low, exp(-exp(eta + qnorm(0.975) * std_error)), tolerance = 1e-5, ignore_attr = TRUE)
})

test_that("ggpredict, families of mgcv with two linear predictors, order of levels", {
  models <- list(
    mgcv::gam(list(count ~ x + char, ~ char + x), data = dat, family = mgcv::ziplss()),
    mgcv::gam(count ~ x + char, data = dat, family = mgcv::ziP()),
    mgcv::gam(list(y ~ x + char, ~char), data = dat, family = mgcv::gaulss())
  )
  newdata <- data.frame(x = mean(dat$x), char = factor(c("a", "b", "c")))
  for (m in models) {
    expected <- as.matrix(predict(m, newdata = newdata))[, 1]
    if (!identical(m$family$family, "gaulss")) {
      expected <- exp(expected)
    }
    for (focal in c("char", "char [c,b,a]", "char [b,c]")) {
      pr <- ggpredict(m, focal, verbose = FALSE)
      level <- match(as.character(pr$x), c("a", "b", "c"))
      expect_equal(pr$predicted, expected[level], tolerance = 1e-5, ignore_attr = TRUE)
    }
    skip_if_not_installed("emmeans")
    pr <- ggemmeans(m, "char", verbose = FALSE)
    level <- match(as.character(pr$x), c("a", "b", "c"))
    expect_equal(pr$predicted, expected[level], tolerance = 1e-5, ignore_attr = TRUE)
  }
})

test_that("ggpredict, zero-inflated families of mgcv, without intervals", {
  m <- mgcv::gam(list(count ~ x, ~x), data = dat, family = mgcv::ziplss())
  for (type in c("fixed", "zero_inflated", "zi_prob")) {
    pr1 <- ggpredict(m, "x [0, 1]", type = type, verbose = FALSE)
    pr2 <- ggpredict(m, "x [0, 1]", type = type, ci_level = NA, verbose = FALSE)
    expect_equal(pr1$predicted, pr2$predicted, tolerance = 1e-5)
    expect_null(pr2$conf.low)
  }
})

test_that("ggpredict, gaulss", {
  models <- list(
    mgcv::gam(list(y ~ x + z + char, ~x), data = dat, family = mgcv::gaulss()),
    mgcv::gam(
      list(y_log ~ x + z + char, ~x),
      data = dat,
      family = mgcv::gaulss(link = list("log", "logb"))
    )
  )
  for (m in models) {
    pr <- ggpredict(m, "x [0, 1]", verbose = FALSE)
    reference <- predict(m, newdata = newdata, type = "response")
    expect_equal(
      pr$predicted,
      reference[, 1],
      tolerance = 1e-5,
      ignore_attr = TRUE
    )
    expect_true(all(pr$conf.low < pr$predicted & pr$predicted < pr$conf.high))
    # without intervals
    pr <- ggpredict(m, "x [0, 1]", ci_level = NA, verbose = FALSE)
    expect_equal(
      pr$predicted,
      reference[, 1],
      tolerance = 1e-5,
      ignore_attr = TRUE
    )
  }
})

test_that("ggemmeans, families of mgcv with two linear predictors", {
  skip_if_not_installed("emmeans")
  models <- list(
    mgcv::gam(list(count ~ x + z, ~x), data = dat, family = mgcv::ziplss()),
    mgcv::gam(count ~ x + z, data = dat, family = mgcv::ziP()),
    mgcv::gam(list(y ~ x + z, ~x), data = dat, family = mgcv::gaulss())
  )
  for (m in models) {
    pr1 <- ggpredict(m, "x [0, 1]", verbose = FALSE)
    pr2 <- ggemmeans(m, "x [0, 1]", verbose = FALSE)
    expect_equal(pr1$predicted, pr2$predicted, tolerance = 1e-5)
    expect_equal(pr1$conf.low, pr2$conf.low, tolerance = 1e-2)
    expect_equal(pr1$conf.high, pr2$conf.high, tolerance = 1e-2)
  }
  expect_error(
    ggemmeans(models[[1]], "x", type = "zi_prob", verbose = FALSE),
    regex = "not available"
  )
  expect_error(
    ggemmeans(models[[2]], "x", type = "zero_inflated", verbose = FALSE),
    regex = "not available"
  )
})

test_that("ggemmeans, families of mgcv with two linear predictors, offsets and vcov", {
  skip_if_not_installed("emmeans")
  newdata <- data.frame(x = mean(dat$x), z = mean(dat$z), char = c("a", "b", "c"))
  formulas <- list(
    list(count ~ x + char, ~ offset(z)),
    list(count ~ x + char + offset(z), ~ offset(x)),
    list(count ~ x + char + offset(z), ~x)
  )
  for (i in formulas) {
    m1 <- mgcv::gam(i, data = dat, family = mgcv::ziplss())
    i[[1]][[2]] <- quote(y)
    m2 <- mgcv::gam(i, data = dat, family = mgcv::gaulss())
    pr <- ggemmeans(m1, "char", verbose = FALSE)
    level <- match(as.character(pr$x), newdata$char)
    expected <- suppressWarnings(predict(m1, newdata = newdata))[level, 1]
    expect_equal(pr$predicted, exp(expected), tolerance = 1e-5, ignore_attr = TRUE)
    pr <- ggemmeans(m2, "char", verbose = FALSE)
    expected <- suppressWarnings(predict(m2, newdata = newdata))[level, 1]
    expect_equal(pr$predicted, expected, tolerance = 1e-5, ignore_attr = TRUE)
  }
  # same standard errors for the default and for a matrix
  for (m in list(m1, m2)) {
    pr1 <- ggemmeans(m, "char", verbose = FALSE)
    pr2 <- ggemmeans(m, "char", vcov = vcov(m), verbose = FALSE)
    pr3 <- ggemmeans(m, "char", vcov = 4 * vcov(m), verbose = FALSE)
    expect_equal(pr2$std.error, pr1$std.error, tolerance = 1e-5)
    expect_equal(pr3$std.error, 2 * pr1$std.error, tolerance = 1e-5)
  }
})

test_that("ggpredict, families of mgcv, smoothing parameter uncertainty and warnings", {
  m <- mgcv::gam(
    list(count ~ s(x) + char, ~ s(x)),
    data = dat[1:300, ],
    family = mgcv::ziplss(),
    method = "REML"
  )
  mm <- suppressWarnings(predict(m, newdata = newdata, type = "lpmatrix"))
  pr1 <- ggpredict(m, "x [0,1]", type = "zero_inflated", verbose = FALSE)
  pr2 <- ggpredict(m, "x [0,1]", type = "zero_inflated", unconditional = TRUE, verbose = FALSE)
  expect_true(all(pr2$std.error > pr1$std.error))
  # difference is only due to the other covariance matrix
  skip_if_not_installed("marginaleffects")
  reference <- suppressWarnings(marginaleffects::predictions(
    m,
    newdata = newdata,
    type = "response",
    vcov = vcov(m, unconditional = TRUE)
  ))
  expect_equal(pr2$std.error, reference$std.error, tolerance = 1e-3)

  # only warnings about factors that are not in all formulas are suppressed
  expect_no_warning(ggpredict(m, "x [0,1]", verbose = FALSE))
  dat$group <- factor(rep_len(1:10, n))
  m <- mgcv::gam(
    list(count ~ x + char + s(group, bs = "re"), ~x),
    data = dat,
    family = mgcv::ziplss()
  )
  expect_warning(ggpredict(m, "x [0,1]", condition = c(group = "11"), verbose = FALSE), regex = "not in original fit")
})

test_that("test_predictions, families of mgcv with two linear predictors", {
  skip_if_not_installed("emmeans")
  models <- list(
    mgcv::gam(list(count ~ x + char, ~ x + char), data = dat, family = mgcv::ziplss()),
    mgcv::gam(count ~ x + char, data = dat, family = mgcv::ziP()),
    mgcv::gam(list(y ~ x + char, ~x), data = dat, family = mgcv::gaulss())
  )
  for (m in models) {
    pr <- ggpredict(m, "char", verbose = FALSE)
    predicted <- setNames(pr$predicted, pr$x)
    out <- test_predictions(m, "char", verbose = FALSE)
    levels1 <- substr(out$char, 1, 1)
    levels2 <- substr(out$char, 3, 3)
    expect_length(unique(out$char), 3)
    expect_equal(
      out$Contrast,
      predicted[levels1] - predicted[levels2],
      tolerance = 1e-4,
      ignore_attr = TRUE
    )
  }
  # delta method for the difference of both means
  newdata <- data.frame(
    x = mean(dat$x),
    char = factor(c(levels1[1], levels2[1]), levels = c("a", "b", "c"))
  )
  mm <- predict(models[[3]], newdata = newdata, type = "lpmatrix")
  difference <- mm[1, ] - mm[2, ]
  std_error <- sqrt(sum(difference * (vcov(models[[3]]) %*% difference)))
  crit <- qt(0.975, df.residual(models[[3]]))
  expect_equal(out$conf.low[1], out$Contrast[1] - crit * std_error, tolerance = 1e-3)

  m <- models[[1]]
  pr <- ggpredict(m, "char", type = "zi_prob", verbose = FALSE)
  expect_error(test_predictions(pr), regex = "only available")
  expect_error(test_predictions(ggpredict(m, "char"), engine = "ggeffects"), regex = "only available")
})

test_that("residualize_over_grid, zero-inflated families of mgcv", {
  m <- mgcv::gam(count ~ x + z, data = dat, family = mgcv::ziP())
  pr <- ggpredict(m, "x [0, 1]", verbose = FALSE)
  expect_message(out <- residualize_over_grid(pr, m), regex = "not available")
  expect_null(out)
  expect_silent(residualize_over_grid(pr, m, verbose = FALSE))
})

test_that("pool_predictions, zero-inflated families of mgcv", {
  m <- mgcv::gam(list(count ~ x, ~x), data = dat, family = mgcv::ziplss())
  for (type in c("fixed", "zi_prob")) {
    pr <- ggpredict(m, "x [0,1]", type = type)
    pooled <- pool_predictions(list(pr, pr, pr))
    expect_equal(pooled$conf.low, pr$conf.low, tolerance = 1e-3)
    expect_equal(pooled$conf.high, pr$conf.high, tolerance = 1e-3)
  }
  # standard errors are on the response scale
  pr <- ggpredict(m, "x [0,1]", type = "zero_inflated")
  pooled <- pool_predictions(list(pr, pr, pr))
  expect_equal(pooled$std.error, pr$std.error / pr$predicted, tolerance = 1e-4)
  skip_if_not_installed("marginaleffects")
  pr <- predict_response(m, "x [0,1]", margin = "empirical", type = "zero_inflated")
  pooled <- pool_predictions(list(pr, pr, pr))
  expect_equal(pooled$std.error, pr$std.error / pr$predicted, tolerance = 1e-4)
})
