skip_on_cran()
skip_on_os(c("mac", "solaris"))

skip_if_not_installed("fixest")
skip_if_not_installed("marginaleffects")

test_that("fixest", {
  # avoid warnings
  fixest::setFixest_nthreads(1)

  data(trade, package = "fixest")

  m1 <- fixest::femlm(
    Euros ~ log(dist_km) | Origin + Destination + Product,
    data = trade
  )
  m2 <- fixest::feols(
    Sepal.Width ~ Petal.Length | Species | Sepal.Length ~ Petal.Width,
    data = iris
  )

  pr <- ggpredict(m1, "dist_km", verbose = FALSE)
  expect_equal(
    pr$predicted,
    predict(m1, newdata = new_data(m1, "dist_km"), type = "response"),
    ignore_attr = TRUE,
    tolerance = 1e-4
  )
  expect_equal(
    pr$conf.low,
    c(
      NaN,
      24438196.27518,
      8475597.63776,
      4561910.58846,
      2939486.79798,
      2090341.12038,
      1582151.07907,
      1250172.49632,
      1019465.88368,
      851577.91446,
      724967.18099,
      626730.22357,
      548717.90853,
      485558.20672,
      433581.87885,
      390206.75598,
      353568.75516,
      322292.22021,
      295342.24535
    ),
    ignore_attr = TRUE,
    tolerance = 1e-4
  )

  pr <- ggpredict(m2, "Petal.Length", verbose = FALSE)
  expect_equal(
    pr$predicted,
    predict(m2, newdata = new_data(m2, "Petal.Length")),
    ignore_attr = TRUE,
    tolerance = 1e-4
  )
  # standard errors depend on both coefficients, i.e. also on the endogenous variable
  mm <- cbind(fit_Sepal.Length = mean(iris$Sepal.Length), Petal.Length = pr$x)
  expected_se <- function(vcm) sqrt(rowSums((mm %*% vcm[colnames(mm), colnames(mm)]) * mm))
  expect_equal(pr$std.error, expected_se(vcov(m2)), tolerance = 1e-4)

  for (i in c("iid", "hetero")) {
    pr <- ggpredict(m2, "Petal.Length", verbose = FALSE, vcov = i)
    expect_equal(pr$std.error, expected_se(vcov(m2, vcov = i)), tolerance = 1e-4)
  }

  # the default differs between versions of fixest, ggeffects uses the matrix of the model (#670)
  m3 <- fixest::feols(
    Sepal.Width ~ Petal.Length | Species | Sepal.Length ~ Petal.Width,
    data = iris,
    vcov = "cluster"
  )
  pr <- ggpredict(m3, "Petal.Length", verbose = FALSE)
  expect_equal(pr$std.error, expected_se(vcov(m2, vcov = "cluster")), tolerance = 1e-4)
})

test_that("fixest, standard errors with special terms and unused levels", {
  fixest::setFixest_nthreads(1)
  set.seed(123)
  d <- data.frame(
    x = rnorm(300),
    f = factor(
      sample(c("a", "b", "c"), 300, replace = TRUE, prob = c(0.2, 0.5, 0.3)),
      levels = c("unused", "a", "b", "c")
    )
  )
  d$y <- d$x + (d$f == "b") + rnorm(300)
  models <- list(
    suppressMessages(fixest::feols(y ~ poly(x, 2) + f, data = d, vcov = "iid")),
    suppressMessages(fixest::feols(y ~ poly(x, 2) + i(f), data = d, vcov = "iid")),
    suppressMessages(fixest::feols(y ~ x + i(f), data = d, vcov = "iid"))
  )
  # same models and same standard errors
  references <- list(
    lm(y ~ poly(x, 2) + f, data = d),
    lm(y ~ poly(x, 2) + f, data = d),
    lm(y ~ x + f, data = d)
  )
  for (j in seq_along(models)) {
    for (i in list(c("a", "b", "c"), c("c", "b"), "b")) {
      pr <- ggpredict(models[[j]], paste0("f [", toString(i), "]"), verbose = FALSE)
      expected <- predict(references[[j]], data.frame(x = mean(d$x), f = i), se.fit = TRUE)$se.fit
      expect_equal(pr$std.error, expected, tolerance = 1e-5, ignore_attr = TRUE)
    }
  }
})

test_that("fixest, standard errors with i(), ordered factors and special names", {
  fixest::setFixest_nthreads(1)
  set.seed(123)
  d <- data.frame(
    x = rnorm(300),
    chr = sample(c("b", "a", "c"), 300, replace = TRUE, prob = c(0.5, 0.2, 0.3)),
    year = rep_len(2001:2006, 300)
  )
  d$ord <- factor(d$chr, levels = c("c", "a", "b"), ordered = TRUE)
  d$f <- d[["my f"]] <- factor(d$chr)
  d$y <- d$x + (d$chr == "b") + rnorm(300)
  # each model has the same standard errors as the linear model
  models <- list(
    f = suppressMessages(fixest::feols(y ~ x + i(f), data = d, vcov = "iid")),
    chr = suppressMessages(fixest::feols(y ~ x + i(chr), data = d, vcov = "iid")),
    ord = fixest::feols(y ~ x + ord, data = d, vcov = "iid"),
    `my f` = fixest::feols(y ~ x + `my f`, data = d, vcov = "iid")
  )
  reference <- lm(y ~ x + f, data = d)
  for (i in names(models)) {
    for (levels in list("a, b, c", "c, b", "b")) {
      pr <- ggpredict(models[[i]], sprintf("%s [%s]", i, levels), verbose = FALSE)
      grid <- data.frame(x = mean(d$x), f = as.character(pr$x))
      expected <- predict(reference, grid, se.fit = TRUE)$se.fit
      expect_equal(pr$std.error, expected, tolerance = 1e-5, ignore_attr = TRUE, info = paste(i, levels))
      expect_equal(sqrt(diag(vcov(pr))), expected, tolerance = 1e-5, ignore_attr = TRUE, info = paste(i, levels))
    }
  }

  # variable is fixed effect and predictor
  m <- suppressMessages(fixest::feols(y ~ i(year, x) | year, data = d, vcov = "iid"))
  pr <- ggpredict(m, "x [1,2]", condition = c(year = 2003), verbose = FALSE)
  se <- sqrt(diag(vcov(m)))[["year::2003:x"]]
  expect_equal(pr$std.error, c(1, 2) * se, tolerance = 1e-5, ignore_attr = TRUE)
})

test_that("fixest, standard errors with dates as fixed effects", {
  set.seed(101)
  d_dates <- data.frame(x = rnorm(80), day = rep(as.Date("2020-01-01") + 0:3, 20))
  d_dates$time <- as.POSIXct(d_dates$day, tz = "UTC")
  d_dates$y <- d_dates$x + rnorm(80)
  for (i in c("day", "time")) {
    m <- fixest::feols(stats::as.formula(paste("y ~ x |", i)), data = d_dates, vcov = "iid")
    out <- ggpredict(m, "x [0,1]", verbose = FALSE)
    expect_equal(out$std.error, c(0, sqrt(stats::vcov(m)[1, 1])), tolerance = 1e-5, ignore_attr = TRUE)
  }
})


test_that("fixest, numeric cluster variable works", {
  set.seed(101) # For reproducibility
  dat <- data.frame(
    y = rnorm(200),
    year = sample(c(2010, 2011, 2012), 200, replace = TRUE),
    var = rnorm(200)
  )
  model <- fixest::feols(y ~ var | year, data = dat)
  out <- ggpredict(model, terms = "var")
  expect_equal(
    out$predicted,
    c(-0.10301, -0.05684, -0.01067, 0.03551, 0.08168, 0.12785, 0.17402),
    tolerance = 1e-4
  )
  expect_length(out$conf.low, length(out$predicted))
  expect_false(anyNA(out$conf.low))

  # standard errors ignore the uncertainty of the fixed effects
  se <- sqrt(diag(vcov(model)))[["var"]]
  out <- ggpredict(model, "var [1,2]", condition = c(year = 2011), verbose = FALSE)
  expect_equal(out$std.error, c(1, 2) * se, tolerance = 1e-5, ignore_attr = TRUE)
  out <- ggpredict(model, c("var [1,2]", "year [2011]"), verbose = FALSE)
  expect_equal(out$std.error, c(1, 2) * se, tolerance = 1e-5, ignore_attr = TRUE)
})
