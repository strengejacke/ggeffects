skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("sandwich")

test_that("ggpredict, vcov can be own function", {
  # example taken from "?clubSandwich::vcovCR"
  m <- 8
  cluster <- factor(rep(LETTERS[1:m], 3 + rpois(m, 5)))
  n <- length(cluster)
  X <- matrix(rnorm(3 * n), n, 3)
  nu <- rnorm(m)[cluster]
  e <- rnorm(n)
  y <- X %*% c(0.4, 0.3, -0.3) + nu + e
  dat <- data.frame(y, X, cluster, row = 1:n)

  # fit linear model
  model_vcov <- lm(y ~ X1 + X2 + X3, data = dat)
  out1 <- ggpredict(model_vcov, "X1", vcov = "HC0")
  out2 <- ggpredict(model_vcov, "X1", vcov = sandwich::vcovHC, vcov_args = list(type = "HC0"))
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-4)

  expect_message(
    ggeffect(model_vcov, "X1", vcov = "HC0"),
    "The following arguments are not supported"
  )

  # test clubsandwich
  skip_if_not_installed("clubSandwich")
  out1 <- ggpredict(
    model_vcov, "X1",
    vcov = clubSandwich::vcovCR,
    vcov_args = list(type = "CR0", cluster = dat$cluster)
  )
  out2 <- ggpredict(model_vcov, "X1", vcov = "CR0", vcov_args = list(cluster = dat$cluster))
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-4)
})


test_that("ggemmeans, vcov can be own function", {
  skip_if_not_installed("emmeans")

  # example taken from "?clubSandwich::vcovCR"
  set.seed(1234)
  m <- 8
  cluster <- factor(rep(LETTERS[1:m], 3 + rpois(m, 5)))
  n <- length(cluster)
  X <- matrix(rnorm(3 * n), n, 3)
  nu <- rnorm(m)[cluster]
  e <- rnorm(n)
  y <- X %*% c(0.4, 0.3, -0.3) + nu + e
  dat <- data.frame(y, X, cluster, row = 1:n)

  # fit linear model
  model_vcov <- lm(y ~ X1 + X2 + X3, data = dat)

  out1 <- ggemmeans(model_vcov, "X1", vcov = "HC0")
  out2 <- ggemmeans(model_vcov, "X1", vcov = sandwich::vcovHC, vcov_args = list(type = "HC0"))
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-4)

  out3 <- ggemmeans(model_vcov, "X1", vcov = sandwich::vcovHC(model_vcov, type = "HC0"))
  expect_equal(out1$conf.low, out3$conf.low, tolerance = 1e-4)

  data(iris)
  fit <- lm(Sepal.Length ~ Species, data = iris)
  out <- predict_response(fit, terms = "Species", margin = "marginalmeans")
  expect_equal(out$conf.low, c(4.86213, 5.79213, 6.44413), tolerance = 1e-4)
  out <- predict_response(fit, terms = "Species", vcov = "HC3", margin = "marginalmeans")
  expect_equal(out$conf.low, c(4.906485, 5.790275, 6.408479), tolerance = 1e-4)
  out2 <- predict_response(fit, terms = "Species", vcov = sandwich::vcovHC, margin = "marginalmeans")
  expect_equal(out$conf.low, out2$conf.low, tolerance = 1e-4)
  vc <- sandwich::vcovHC(fit, type = "HC3")
  out3 <- as.data.frame(emmeans::emmeans(fit, "Species", vcov = vc))
  expect_equal(out$conf.low, out3$lower.CL, tolerance = 1e-4)
})


test_that("ggpredict, CI based on robust SE", {
  data(iris)
  fit <- lm(Sepal.Length ~ Species, data = iris)
  out <- ggpredict(fit, terms = "Species", vcov = "HC1")
  expect_equal(out$conf.low, c(4.90749, 5.79174, 6.41028), tolerance = 1e-4)
  out2 <- ggpredict(fit, terms = "Species", vcov = "HC1")
  expect_equal(out$conf.low, out2$conf.low, tolerance = 1e-4)
})


test_that("ggemmeans and clubsandwich", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("clubSandwich")
  data(mtcars)
  fit <- lm(mpg ~ hp + as.factor(cyl), data = mtcars)
  mtcars$gear <- as.factor(mtcars$gear)
  out <- ggemmeans(
    fit,
    terms = "cyl",
    vcov = clubSandwich::vcovCR(fit, type = "CR0", cluster = mtcars$gear)
  )
  expect_equal(out$conf.low, c(21.60913, 17.71294, 14.6084), tolerance = 1e-4)
})

test_that("robust SE with held-constant character predictor and poly()", {
  skip_if_not_installed("sandwich")
  set.seed(1)
  d <- data.frame(
    x = rnorm(100), z = rnorm(100), t = runif(100, 1, 3), g = rep(c("a", "b"), 50),
    stringsAsFactors = FALSE
  )
  d$y <- d$x + 0.5 * d$x^2 + (d$g == "b") + rnorm(100)
  d$gf <- factor(d$g)
  formulas <- c(
    "y ~ poly(x, 2) + %s",
    "y ~ poly(x, 2) * %s",
    "y ~ poly(x, 2) + offset(log(t)) + %s + scale(z)"
  )
  for (f in formulas) {
    fit_chr <- glm(stats::as.formula(sprintf(f, "g")), data = d)
    fit_fct <- glm(stats::as.formula(sprintf(f, "gf")), data = d)
    out_chr <- predict_response(fit_chr, "x [-1, 0, 1]", condition = c(g = "a"), vcov = "HC3", verbose = FALSE)
    out_fct <- predict_response(fit_fct, "x [-1, 0, 1]", condition = c(gf = "a"), vcov = "HC3", verbose = FALSE)
    expect_equal(out_chr$predicted, out_fct$predicted, tolerance = 1e-4)
    expect_equal(out_chr$conf.low, out_fct$conf.low, tolerance = 1e-4)
    expect_equal(out_chr$conf.high, out_fct$conf.high, tolerance = 1e-4)
  }
})

test_that("robust SE for character predictors, factor levels in terms and two focal terms", {
  # the data grid stores levels in order of appearance ("b" before "a") or in
  # the order given in `terms`, the fitted model uses sorted levels
  set.seed(123)
  d <- data.frame(x = c("b", "c", sample(c("a", "b", "c"), 298, replace = TRUE)), z = rnorm(300))
  d$y <- c(a = 0, b = 1, c = -1)[d$x] + d$z + rnorm(300)
  d$yb <- rbinom(300, 1, stats::plogis(c(a = 0, b = 1, c = -1)[d$x] + 0.5 * d$z))
  d$xf <- factor(d$x)
  se_hc3 <- function(model, newdata) {
    tt <- stats::delete.response(stats::terms(model))
    X <- stats::model.matrix(tt, stats::model.frame(tt, newdata, xlev = model$xlevels))
    sqrt(rowSums((X %*% sandwich::vcovHC(model, type = "HC3")) * X))
  }
  m_chr <- lm(y ~ x + z, data = d)
  m_fct <- lm(y ~ xf + z, data = d)
  out <- predict_response(m_chr, "x", vcov = "HC3", verbose = FALSE)
  expected <- se_hc3(m_chr, data.frame(x = out$x, z = mean(d$z)))
  expect_equal(out$std.error, expected, tolerance = 1e-6, ignore_attr = TRUE)
  for (focal in c("xf [c, b, a]", "xf [b, c]")) {
    out <- predict_response(m_fct, focal, vcov = "HC3", verbose = FALSE)
    expected <- se_hc3(m_fct, data.frame(xf = out$x, z = mean(d$z)))
    expect_equal(out$std.error, expected, tolerance = 1e-6, ignore_attr = TRUE)
  }
  # glm, standard errors are sorted like the rows of the data grid
  m_glm <- glm(yb ~ xf + z, data = d, family = binomial())
  out <- predict_response(m_glm, c("xf", "z [-1, 1]"), vcov = "HC3", verbose = FALSE)
  z_values <- as.numeric(as.character(out$group))
  expected <- se_hc3(m_glm, data.frame(xf = out$x, z = z_values))
  expect_equal(out$std.error, expected, tolerance = 1e-6, ignore_attr = TRUE)
})


skip_if_not_installed("marginaleffects")

test_that("ggaverage, CI based on robust SE", {
  data(iris)
  fit <- lm(Sepal.Length ~ Species, data = iris)
  out <- predict_response(fit, terms = "Species", margin = "average")
  expect_equal(out$conf.low, c(4.86213, 5.79213, 6.44413), tolerance = 1e-4)
  out <- predict_response(fit, terms = "Species", vcov = "HC1", margin = "average")
  expect_equal(out$conf.low, c(4.90749, 5.79174, 6.41028), tolerance = 1e-4)
  out <- ggaverage(fit, terms = "Species", vcov = "HC1")
  expect_equal(out$conf.low, c(4.90749, 5.79174, 6.41028), tolerance = 1e-4)
})
