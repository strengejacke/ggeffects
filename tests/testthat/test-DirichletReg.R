skip_on_cran()
skip_if_not_installed("DirichletReg")

arctic <- DirichletReg::ArcticLake
arctic$Y <- suppressWarnings(DirichletReg::DR_data(arctic[, 1:3]))
m <- DirichletReg::DirichReg(Y ~ depth, data = arctic)
newdata <- data.frame(depth = c(10, 50, 90))

test_that("ggpredict() returns expected proportions per response level", {
  set.seed(123)
  out <- ggpredict(m, "depth [10, 50, 90]")
  ref <- predict(m, newdata = newdata)
  expect_identical(unique(out$response.level), c("sand", "silt", "clay"))
  expect_equal(out$predicted, as.vector(t(ref)), tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(
    as.vector(tapply(out$predicted, out$x, sum)),
    c(1, 1, 1),
    tolerance = 1e-6
  )
  expect_true(all(out$conf.low <= out$predicted & out$predicted <= out$conf.high))
  expect_true(all(out$conf.low >= 0 & out$conf.high <= 1))
  expect_identical(attributes(out)$response.name, "Y")
})

test_that("ggpredict() standard errors match the delta method", {
  set.seed(123)
  out <- ggpredict(m, "depth [10, 50, 90]", nsim = 4000)
  # closed form: mu_c = exp(x b_c) / sum_k exp(x b_k), d mu_c / d b_k = mu_c (1[c = k] - mu_k) x
  b <- coef(m)
  vc <- stats::vcov(m)
  ref_se <- unlist(lapply(newdata$depth, function(d) {
    x <- c(1, d)
    eta <- vapply(b, function(i) sum(i * x), numeric(1))
    mu <- exp(eta) / sum(exp(eta))
    vapply(seq_along(mu), function(cc) {
      grad <- unlist(lapply(seq_along(mu), function(k) mu[cc] * ((cc == k) - mu[k]) * x))
      sqrt(drop(t(grad) %*% vc %*% grad))
    }, numeric(1))
  }))
  expect_equal(out$std.error, ref_se, tolerance = 0.1, ignore_attr = TRUE)
})

test_that("ggpredict() works for the alternative parametrization", {
  m2 <- DirichletReg::DirichReg(Y ~ depth | depth, data = arctic, model = "alternative")
  set.seed(123)
  out <- ggpredict(m2, "depth [10, 50, 90]")
  ref <- predict(m2, newdata = newdata)
  expect_equal(out$predicted, as.vector(t(ref)), tolerance = 1e-6, ignore_attr = TRUE)
  expect_s3_class(plot(out), "ggplot")
})
