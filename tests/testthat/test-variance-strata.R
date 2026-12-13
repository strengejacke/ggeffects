test_that("factor-valued variance strata use ordinary typical values", {
  skip_if_not_installed("nlme")
  d <- nlme::Orthodont
  d$baseline <- rep(c(0.25, -0.5, 0.75), length.out = nrow(d))
  fit <- nlme::lme(
    distance ~ age + baseline,
    data = d,
    random = ~ 1 | Subject,
    weights = nlme::varIdent(form = ~ 1 | Sex)
  )

  grid <- data_grid(fit, "age")
  expect_equal(grid$baseline, rep(mean(d$baseline), nrow(grid)))

  result <- ggpredict(fit, "age")
  expected <- stats::predict(fit, newdata = grid, level = 0)
  expect_equal(result$predicted, as.numeric(expected))
  expect_true(all(is.finite(result$conf.low)))
})

test_that("numeric case weights still determine typical values", {
  d <- mtcars
  d$weights <- seq_len(nrow(d))
  fit <- stats::lm(mpg ~ wt + hp, data = d, weights = weights)
  grid <- data_grid(fit, "wt [2, 3]")

  expected <- stats::weighted.mean(d$hp, d$weights)
  expect_equal(grid$hp, rep(expected, nrow(grid)))
})
