skip_on_os(c("mac", "solaris"))
skip_if_not_installed("logistf", minimum_version = "1.26.0")
skip_if_not_installed("effects")
skip_if_not_installed("emmeans")

test_that("ggpredict, logistf", {
  data(sex2, package = "logistf")
  m1 <- logistf::logistf(case ~ age + oc, data = sex2)
  pr <- ggpredict(m1, "age")
  expect_equal(pr$predicted[1], 0.5660724, tolerance = 1e-3)
  # confidence intervals
  expect_equal(pr$conf.low, c(0.48239, 0.22581), tolerance = 1e-3)
  pr <- ggeffect(m1, "age")
  expect_equal(pr$predicted[1], 0.5762638, tolerance = 1e-3)
  pr <- ggemmeans(m1, "age")
  expect_equal(pr$predicted[1], 0.5660724, tolerance = 1e-3)
})

test_that("ggpredict, flic amd flac", {
  data(sex2, package = "logistf")
  m1 <- logistf::flic(logistf::logistf(case ~ age + oc, data = sex2))
  pr <- ggpredict(m1, "age")
  expect_equal(pr$predicted[1], 0.5660881, tolerance = 1e-3)
  expect_equal(pr$conf.low, c(0.51046, 0.25062), tolerance = 1e-3)
  m2 <- logistf::flac(logistf::logistf(case ~ age + oc, data = sex2), data = sex2)
  pr <- ggpredict(m2, "age")
  expect_equal(pr$predicted[1], 0.5660816, tolerance = 1e-3)
  expect_equal(pr$conf.low, c(0.48229, 0.2253), tolerance = 1e-3)
})

test_that("ggpredict, logistf, factor held constant", {
  set.seed(123)
  d <- data.frame(x = rnorm(200), f = factor(rep_len(c("a", "b", "c"), 200)))
  d$char <- as.character(d$f)
  d$y <- rbinom(200, 1, plogis(d$x))
  d$num <- as.numeric(d$f)
  models <- list(
    logistf::logistf(y ~ x + f, data = d),
    logistf::flic(logistf::logistf(y ~ x + char, data = d)),
    logistf::logistf(y ~ x + factor(num), data = d)
  )
  for (m in models) {
    pr <- ggpredict(m, "x [0, 1]", verbose = FALSE)
    # level "a" is the reference level
    expected <- plogis(coef(m)[["(Intercept)"]] + c(0, coef(m)[["x"]]))
    expect_equal(pr$predicted, expected, tolerance = 1e-5)
    expect_true(all(pr$conf.low < pr$predicted & pr$predicted < pr$conf.high))
  }
})

test_that("ggpredict, logistf, order of character values", {
  set.seed(123)
  d <- data.frame(x = rnorm(200), f = gl(2, 1, 200), char = rep_len(c("b", "c", "a"), 200))
  d$y <- rbinom(200, 1, plogis(d$x + (d$char == "a")))
  m <- logistf::logistf(y ~ x + f + char, data = d)
  expected <- plogis(coef(m)[["(Intercept)"]] + coef(m)[["x"]] * mean(d$x) + c(0, coef(m)[c("charb", "charc")]))
  for (focal in c("char", "char [c,b,a]")) {
    pr <- ggpredict(m, focal, verbose = FALSE)
    expect_equal(pr$predicted[order(as.character(pr$x))], expected, tolerance = 1e-4, ignore_attr = TRUE)
  }
})
