skip_on_os(c("mac", "solaris"))

data(mtcars)
mtcars$cyl2 <- factor(mtcars$cyl)
m1 <- lm(mpg ~ hp + factor(cyl) + gear, data = mtcars)
m2 <- lm(mpg ~ hp + cyl2 + gear, data = mtcars)

test_that("ggpredict, lm", {
  pr1 <- ggpredict(m1, "gear")
  pr2 <- ggpredict(m2, "gear")
  expect_equal(pr1$conf.high, c(24.7192, 25.9456, 28.2348), tolerance = 1e-3)
  expect_equal(pr2$conf.high, c(24.7192, 25.9456, 28.2348), tolerance = 1e-3)
  expect_equal(pr1$conf.high, pr2$conf.high, tolerance = 1e-3)
})

test_that("ggpredict, lm", {
  skip_if_not_installed("sandwich")
  pr1 <- ggpredict(m1, "gear", vcov = "HC")
  pr2 <- ggpredict(m2, "gear", vcov = "HC")
  expect_equal(pr1$conf.high, c(24.3244, 26.0561, 28.7104), tolerance = 1e-3)
  expect_equal(pr2$conf.high, c(24.3244, 26.0561, 28.7104), tolerance = 1e-3)
  expect_equal(pr1$conf.high, pr2$conf.high, tolerance = 1e-3)
})

test_that("ggpredict, on-the-fly factor", {
  data(mtcars)
  m <- lm(mpg ~ gear + as.factor(cyl) + wt, data = mtcars)
  dat_categorical <- ggpredict(m, terms = c("cyl", "wt"))
  expect_identical(attributes(dat_categorical)$x.is.factor, "1")
})

test_that("ggpredict, on-the-fly factor-2", {
  data(mtcars)
  mtcars$cyl <- as.factor(mtcars$cyl)
  m <- lm(mpg ~ gear + cyl + wt, data = mtcars)
  dat_categorical <- ggpredict(m, terms = c("cyl", "wt"))
  expect_identical(attributes(dat_categorical)$x.is.factor, "1")
})

test_that("ggpredict, on-the-fly factor-3", {
  data(mtcars)
  m <- lm(mpg ~ gear + cyl + wt, data = mtcars)
  dat_categorical <- ggpredict(m, terms = c("cyl", "wt"))
  expect_identical(attributes(dat_categorical)$x.is.factor, "0")
})

test_that("ggpredict, on-the-fly factor() of a factor, character or logical", {
  set.seed(123)
  d <- data.frame(z = rnorm(100), g = factor(sample(letters[1:3], 100, TRUE)))
  d$chr <- as.character(d$g)
  d$lgl <- rep(c(TRUE, FALSE), 50)
  d$y <- rnorm(100) + d$z + as.numeric(d$g)
  d$g2 <- d$g
  d$lgl2 <- factor(d$lgl)
  ref <- ggpredict(lm(y ~ z + g2 + lgl2, data = d), "z")
  expect_equal(
    ggpredict(lm(y ~ z + factor(g) + factor(lgl), data = d), "z")$predicted,
    ref$predicted,
    tolerance = 1e-6
  )
  expect_equal(
    ggpredict(lm(y ~ z + as.factor(chr) + as.factor(lgl), data = d), "z")$predicted,
    ref$predicted,
    tolerance = 1e-6
  )
  # focal term
  ref <- ggpredict(lm(y ~ z * g2, data = d), c("z", "g2"))
  expect_equal(
    ggpredict(lm(y ~ z * as.factor(g), data = d), c("z", "g"))$predicted,
    ref$predicted,
    tolerance = 1e-6
  )
})
