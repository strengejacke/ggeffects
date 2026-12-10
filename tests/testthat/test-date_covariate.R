skip_on_cran()

test_that("ggpredict() holds Date covariates constant", {
  set.seed(1)
  d <- data.frame(
    x = rnorm(100),
    dt = as.Date("2020-01-01") + sample(0:100, 100, TRUE)
  )
  d$dt[1:10] <- as.Date("2020-03-01")
  d$y <- d$x + as.numeric(d$dt) / 100 + rnorm(100)
  m <- lm(y ~ x + dt, data = d)
  out <- ggpredict(m, "x [0, 1]")
  mode_date <- as.Date("2020-03-01")
  expected <- predict(m, data.frame(x = c(0, 1), dt = mode_date))
  expect_equal(out$predicted, unname(expected), tolerance = 1e-6)
})
