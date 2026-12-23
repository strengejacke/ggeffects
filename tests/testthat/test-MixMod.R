skip_on_cran()
skip_on_os(c("mac", "solaris", "linux"))

skip_if_not_installed("emmeans")
skip_if_not_installed("GLMMadaptive")
skip_if_not_installed("lme4")
skip_if_not_installed("withr")

test_that("ggpredict", {
  data(fish, package = "ggeffects")
  set.seed(123)
  m1 <- GLMMadaptive::mixed_model(
    count ~ child + camper,
    random = ~ 1 | persons,
    zi_fixed = ~ child + livebait,
    zi_random = ~ 1 | persons,
    data = fish,
    family = GLMMadaptive::zi.poisson()
  )
  m2 <- GLMMadaptive::mixed_model(
    nofish ~ xb + zg,
    random = ~ 1 | persons,
    data = fish,
    family = binomial
  )
  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      set.seed(123)
      expect_message(expect_message(
        {
          p <- ggpredict(m1, c("child", "camper"), type = "zero_inflated")
        },
        regex = "You are calculating adjusted"
      ), regex = "Results for MixMod-objects")
      grid <- expand.grid(camper = c("0", "1"), child = 0:3)
      grid <- cbind(grid, livebait = "0", persons = 1)
      expect_equal(
        p$predicted,
        predict(m1, newdata = grid, type = "mean_subject"),
        tolerance = 1e-4,
        ignore_attr = TRUE
      )
      # the upper limit is not affected if the lower limit is zero
      expect_equal(p$conf.high - p$predicted, qnorm(0.975) * p$std.error, tolerance = 0.2)
    }
  )

  set.seed(123)
  p <- ggpredict(m1, c("child", "camper"), type = "zero_inflated_random", condition = c(count = 3.296), verbose = FALSE)
  expect_equal(p$predicted[1], 4.982773, tolerance = 1e-2)

  set.seed(123)
  p <- ggpredict(m1, c("child", "camper"), type = "zero_inflated_random", condition = c(count = 0), verbose = FALSE)
  expect_equal(p$predicted[1], 0.5115884, tolerance = 1e-2)

  set.seed(123)
  p <- ggemmeans(m1, c("child", "camper"), type = "zero_inflated", verbose = FALSE)
  # the linear predictor of the zero component is averaged over "livebait"
  grid <- expand.grid(camper = 0:1, child = 0:3)
  expected <- exp(cbind(1, grid$child, grid$camper) %*% m1$coefficients) *
    (1 - plogis(cbind(1, grid$child, 0.5) %*% m1$gammas))
  expect_equal(p$predicted, as.vector(expected), tolerance = 1e-4)

  set.seed(123)
  p <- ggemmeans(m1, c("child", "camper"), type = "zero_inflated", interval = "prediction", verbose = FALSE)
  expect_equal(p$predicted, as.vector(expected), tolerance = 1e-4)

  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      expect_message(expect_message(expect_message(ggpredict(m1, c("child", "camper"), type = "fixed"))))
    }
  )
  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      expect_message(expect_message(expect_message(expect_message(ggpredict(m2, "zg", type = "zero_inflated")))))
    }
  )
})

test_that("ggpredict, zero-inflated, ordered factors", {
  set.seed(123)
  d <- data.frame(g = sample(c("lo", "mid", "hi"), 400, replace = TRUE), x = rnorm(400), id = rep(1:40, each = 10))
  d$f <- factor(d$g, levels = c("lo", "mid", "hi"))
  d$o <- factor(d$g, levels = c("lo", "mid", "hi"), ordered = TRUE)
  d$y <- rpois(400, exp(0.3 + 0.3 * d$x + 0.4 * as.integer(d$f))) * rbinom(400, 1, 0.7)
  m_f <- GLMMadaptive::mixed_model(
    y ~ x + f,
    random = ~ 1 | id,
    zi_fixed = ~f,
    family = GLMMadaptive::zi.poisson(),
    data = d
  )
  m_o <- GLMMadaptive::mixed_model(
    y ~ x + o,
    random = ~ 1 | id,
    zi_fixed = ~o,
    family = GLMMadaptive::zi.poisson(),
    data = d
  )
  set.seed(1)
  out_f <- suppressMessages(ggpredict(m_f, "f", type = "zero_inflated", nsim = 5000))
  set.seed(1)
  out_o <- suppressMessages(ggpredict(m_o, "o", type = "zero_inflated", nsim = 5000))
  expect_equal(out_o$predicted, out_f$predicted, tolerance = 0.02)
  expect_equal(out_o$conf.low, out_f$conf.low, tolerance = 0.02)
  expect_equal(out_o$conf.high, out_f$conf.high, tolerance = 0.02)
})

test_that("ggpredict, zero-inflated, factors and special terms", {
  set.seed(123)
  n <- 500
  d <- data.frame(x = rnorm(n), z = rnorm(n), f = factor(sample(c("a", "b", "c"), n, replace = TRUE)))
  d$id <- rep(1:25, each = 20)
  d$y <- rpois(n, exp(0.3 + 0.3 * d$x + 0.4 * (d$f == "b") + rnorm(25, 0, 0.3)[d$id])) * rbinom(n, 1, 0.7)
  m <- GLMMadaptive::mixed_model(
    y ~ poly(x, 2) + poly(z, 2) + f,
    random = ~ 1 | id,
    zi_fixed = ~ x + f,
    family = GLMMadaptive::zi.poisson(),
    data = d
  )
  # design matrix of both parts, and derivative of the logarithm of the expected value
  grid <- new_data(m, "x [-1,0,1]", condition = c(f = "b"))
  X <- cbind(1, predict(poly(d$x, 2), grid$x), predict(poly(d$z, 2), grid$z), 1, 0)
  Z <- cbind(1, grid$x, 1, 0)
  gradient <- cbind(X, -Z * plogis(drop(Z %*% m$gammas)))
  V <- vcov(m)
  zi <- startsWith(colnames(V), "zi_")
  # the simulation ignores the covariance of both parts
  V[zi, !zi] <- 0
  V[!zi, zi] <- 0
  V <- V[colnames(V) != "D_11", colnames(V) != "D_11"]
  expected <- predict(m, newdata = grid, type = "mean_subject")
  se <- expected * sqrt(rowSums((gradient %*% V) * gradient))

  out1 <- ggpredict(m, "x [-1,0,1]", type = "zero_inflated", condition = c(f = "b"), nsim = 5000, verbose = FALSE)
  out2 <- ggpredict(m, c("x [-1,0,1]", "f [b]"), type = "zero_inflated", nsim = 5000, verbose = FALSE)
  for (out in list(out1, out2)) {
    expect_equal(out$predicted, expected, tolerance = 1e-6, ignore_attr = TRUE)
    expect_equal(out$conf.high - out$conf.low, 2 * qnorm(0.975) * se, tolerance = 0.05, ignore_attr = TRUE)
  }
})

test_that("ggpredict, ordered factors", {
  set.seed(123)
  d <- data.frame(g = sample(c("lo", "mid", "hi"), 400, replace = TRUE), id = rep(1:40, each = 10))
  d$f <- factor(d$g, levels = c("lo", "mid", "hi"))
  d$o <- factor(d$g, levels = c("lo", "mid", "hi"), ordered = TRUE)
  d$y <- rpois(400, exp(0.3 + 0.4 * as.integer(d$f)))
  m_f <- GLMMadaptive::mixed_model(y ~ f, random = ~ 1 | id, family = poisson(), data = d)
  m_o <- GLMMadaptive::mixed_model(y ~ o, random = ~ 1 | id, family = poisson(), data = d)
  out_f <- ggpredict(m_f, "f", verbose = FALSE)
  out_o <- ggpredict(m_o, "o", verbose = FALSE)
  expect_equal(out_o$predicted, out_f$predicted, tolerance = 1e-3)
  expect_equal(out_o$conf.low, out_f$conf.low, tolerance = 1e-3)
})

test_that("ggpredict, zero-inflated, factor() in the formula", {
  set.seed(123)
  zi_factor <- data.frame(x = rnorm(400), num = rep(c(2, 5), 200), g = rep(1:20, each = 20))
  zi_factor$f <- factor(zi_factor$num)
  zi_factor$y <- rpois(400, exp(0.5 + 0.3 * zi_factor$x + 0.4 * (zi_factor$num == 5))) * rbinom(400, 1, 0.7)
  m1 <- GLMMadaptive::mixed_model(
    y ~ x + factor(num),
    random = ~ 1 | g,
    zi_fixed = ~ factor(num),
    family = GLMMadaptive::zi.poisson(),
    data = zi_factor
  )
  m2 <- GLMMadaptive::mixed_model(
    y ~ x + f,
    random = ~ 1 | g,
    zi_fixed = ~f,
    family = GLMMadaptive::zi.poisson(),
    data = zi_factor
  )
  set.seed(123)
  out1 <- ggpredict(m1, "x [0,1]", type = "zero_inflated", verbose = FALSE)
  set.seed(123)
  out2 <- ggpredict(m2, "x [0,1]", type = "zero_inflated", verbose = FALSE)
  expect_equal(out1$predicted, out2$predicted, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-2)
})

test_that("ggemmeans, zero-inflated, components with different predictors", {
  set.seed(123)
  n <- 600
  mix_data <- data.frame(
    x = rnorm(n),
    f = factor(rep_len(c("lo", "mid", "hi"), n), levels = c("lo", "mid", "hi")),
    id = rep(1:30, each = 20)
  )
  mix_data$o <- factor(mix_data$f, ordered = TRUE)
  mix_data$y <- rpois(n, exp(0.5 + 0.4 * mix_data$x + rnorm(30, 0, 0.3)[mix_data$id]))
  mix_data$y <- mix_data$y * rbinom(n, 1, plogis(1.5 - 0.7 * as.integer(mix_data$f)))
  m <- GLMMadaptive::mixed_model(
    y ~ x,
    random = ~ 1 | id,
    zi_fixed = ~f,
    family = GLMMadaptive::zi.poisson(),
    data = mix_data
  )
  X <- cbind(1, c(-1, 0, 1))
  Z <- cbind(1, c(0, 1, 0), c(0, 0, 1))
  zi_prob <- plogis(drop(Z %*% m$gammas))

  # marginal means for a predictor of the count component or of the zero component
  out <- ggemmeans(m, "x [-1,0,1]", type = "zero_inflated", verbose = FALSE)
  expected <- exp(X %*% m$coefficients) * (1 - plogis(sum(colMeans(Z) * m$gammas)))
  expect_equal(out$predicted, as.vector(expected), tolerance = 1e-4)
  out <- ggemmeans(m, "f", type = "zero_inflated", verbose = FALSE)
  count <- exp(sum(c(1, mean(mix_data$x)) * m$coefficients))
  expect_identical(as.character(out$x), c("lo", "mid", "hi"))
  expect_equal(out$predicted, count * (1 - zi_prob), tolerance = 1e-4, ignore_attr = TRUE)
  out <- ggemmeans(m, c("x [1,0]", "f"), type = "zero_inflated", verbose = FALSE)
  expected <- exp(drop(cbind(1, out$x) %*% m$coefficients)) * (1 - zi_prob[as.integer(out$group)])
  expect_equal(out$predicted, expected, tolerance = 1e-4, ignore_attr = TRUE)

  # zero-inflation probabilities
  V <- vcov(m)
  V <- V[startsWith(colnames(V), "zi_"), startsWith(colnames(V), "zi_")]
  se <- sqrt(rowSums((Z %*% V) * Z))
  out <- ggpredict(m, "f", type = "zi_prob", verbose = FALSE)
  expect_equal(out$predicted, zi_prob, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.low, plogis(qlogis(zi_prob) - 1.96 * se), tolerance = 1e-2, ignore_attr = TRUE)

  # no intervals requested
  for (fun in c(ggpredict, ggemmeans)) {
    out <- fun(m, "x [0]", type = "zero_inflated", ci_level = NA, verbose = FALSE)
    expect_null(out$conf.low)
    expect_equal(out$predicted, fun(m, "x [0]", type = "zero_inflated", verbose = FALSE)$predicted, tolerance = 1e-6)
  }

  # covariance matrix with a slightly negative eigenvalue
  m2 <- m
  decomposition <- eigen(vcov(m), symmetric = TRUE)
  values <- decomposition$values
  values[length(values)] <- -1e-4 * values[1]
  m2$Hessian <- solve(decomposition$vectors %*% (values * t(decomposition$vectors)))
  dimnames(m2$Hessian) <- dimnames(m$Hessian)
  expect_true(min(eigen(vcov(m2), symmetric = TRUE)$values) < 0)
  set.seed(123)
  out1 <- ggemmeans(m, "f", type = "zero_inflated", verbose = FALSE)
  set.seed(123)
  out2 <- ggemmeans(m2, "f", type = "zero_inflated", verbose = FALSE)
  expect_equal(out1$predicted, out2$predicted, tolerance = 1e-5)
  expect_equal(out1$std.error, out2$std.error, tolerance = 0.15)

  # ordered factors in both components
  m <- GLMMadaptive::mixed_model(
    y ~ x + o,
    random = ~ 1 | id,
    zi_fixed = ~o,
    family = GLMMadaptive::zi.poisson(),
    data = mix_data
  )
  grid <- data.frame(x = 0, o = factor(levels(mix_data$o), levels = levels(mix_data$o), ordered = TRUE))
  out <- ggpredict(m, "o", type = "zero_inflated", condition = c(x = 0), verbose = FALSE)
  expect_equal(out$predicted, predict(m, newdata = grid, type = "mean_subject"), tolerance = 1e-4, ignore_attr = TRUE)
  out <- ggpredict(m, "o", type = "zi_prob", verbose = FALSE)
  expect_equal(out$predicted, predict(m, newdata = grid, type = "zero_part"), tolerance = 1e-4, ignore_attr = TRUE)
  out <- ggpredict(m, "x [0,1]", type = "zero_inflated", condition = c(o = "hi"), verbose = FALSE)
  grid <- data.frame(x = 0:1, o = grid$o[c(3, 3)])
  expect_equal(out$predicted, predict(m, newdata = grid, type = "mean_subject"), tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("ggemmeans, prediction intervals for hurdle.lognormal()", {
  skip_if_not_installed("emmeans")
  set.seed(123)
  hurdle_data <- data.frame(id = gl(40, 6), x = runif(240))
  effects <- rnorm(40, 0, 0.3)[hurdle_data$id]
  # the logarithm of the positive values has a residual standard deviation of 0.5
  hurdle_data$y <- exp(0.5 * hurdle_data$x + effects + rnorm(240, 0, 0.5)) * rbinom(240, 1, 0.8)
  m <- GLMMadaptive::mixed_model(
    y ~ x,
    random = ~ 1 | id,
    zi_fixed = ~1,
    data = hurdle_data,
    family = GLMMadaptive::hurdle.lognormal(),
    n_phis = 1
  )
  set.seed(123)
  out1 <- ggemmeans(m, "x [0,1]", type = "zero_inflated", verbose = FALSE)
  set.seed(123)
  out2 <- ggemmeans(m, "x [0,1]", type = "zero_inflated", interval = "prediction", verbose = FALSE)
  # the residuals are on the log scale
  distance <- sqrt(log(out1$conf.high / out1$predicted)^2 + (qnorm(0.975) * exp(m$phis))^2)
  expect_equal(out2$conf.high, out1$predicted * exp(distance), tolerance = 1e-3)
  expect_true(all(out2$conf.low > 0))
})
