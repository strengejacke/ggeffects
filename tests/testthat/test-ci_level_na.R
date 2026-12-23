skip_on_cran()

set.seed(123)
d_no_ci <- data.frame(x = rnorm(200), z = rnorm(200))
d_no_ci$y <- 1 + d_no_ci$x + d_no_ci$z + rnorm(200)
d_no_ci$y_censored <- pmax(d_no_ci$y, 0)
d_no_ci$binary <- rbinom(200, 1, plogis(d_no_ci$x))
d_no_ci$ordinal <- cut(
  d_no_ci$x + rlogis(200),
  c(-Inf, -1, 1, Inf),
  labels = c("low", "mid", "high"),
  ordered_result = TRUE
)
d_no_ci$time <- rexp(200, exp(d_no_ci$x))

expect_no_ci <- function(model, ...) {
  pr1 <- ggpredict(model, "x [0, 1]", verbose = FALSE, ...)
  pr2 <- ggpredict(model, "x [0, 1]", ci_level = NA, verbose = FALSE, ...)
  expect_equal(pr1$predicted, pr2$predicted, tolerance = 1e-5, ignore_attr = TRUE)
  expect_false(is.null(pr1$conf.low))
  expect_null(pr2$conf.low)
}

test_that("ci_level = NA, logistf", {
  skip_if_not_installed("logistf")
  expect_no_ci(logistf::logistf(binary ~ x + z, data = d_no_ci))
})

test_that("ci_level = NA, glmrob", {
  skip_if_not_installed("robustbase")
  expect_no_ci(robustbase::glmrob(binary ~ x + z, data = d_no_ci, family = binomial()))
})

test_that("ci_level = NA, survreg", {
  skip_if_not_installed("survival")
  m <- survival::survreg(survival::Surv(time) ~ x + z, data = d_no_ci)
  expect_no_ci(m)
  expect_no_ci(m, type = "quantile", p = c(0.1, 0.5))
})

test_that("ci_level = NA, tobit", {
  skip_if_not_installed("AER")
  expect_no_ci(AER::tobit(y_censored ~ x + z, data = d_no_ci))
})

test_that("ci_level = NA, rq", {
  skip_if_not_installed("quantreg")
  expect_no_ci(quantreg::rq(y ~ x + z, data = d_no_ci))
})

test_that("ci_level = NA, lrm and ols", {
  skip_if_not_installed("rms")
  expect_no_ci(rms::lrm(binary ~ x + z, data = d_no_ci))
  expect_no_ci(rms::ols(y ~ x + z, data = d_no_ci))
})

test_that("one value of the focal term, ordinal lrm", {
  skip_if_not_installed("rms")
  m <- rms::lrm(ordinal ~ x + z, data = d_no_ci)
  pr1 <- ggpredict(m, "x [0, 1]", verbose = FALSE)
  pr2 <- ggpredict(m, "x [1]", verbose = FALSE)
  expect_identical(nrow(pr2), 3L)
  expect_equal(pr1$predicted[pr1$x == 1], pr2$predicted, tolerance = 1e-5)
})
