test_that("binary multinom predictions have logit-scale Wald intervals", {
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")

  d <- MASS::birthwt
  d$race <- factor(d$race)
  fit <- nnet::multinom(low ~ age + lwt + race, data = d, trace = FALSE, maxit = 1000)
  glm_fit <- stats::glm(low ~ age + lwt + race, data = d, family = stats::binomial())
  terms <- "age [18, 25]"
  condition <- c(race = "2")
  grid <- data_grid(fit, terms, condition = condition)
  reference <- stats::predict(glm_fit, newdata = grid, type = "link", se.fit = TRUE)
  critical <- stats::qnorm(0.95)

  result <- ggpredict(fit, terms, condition = condition, ci_level = 0.9)
  expect_equal(result$predicted, as.numeric(stats::predict(fit, grid, type = "probs")))
  expect_equal(result$std.error, as.numeric(reference$se.fit), tolerance = 1e-4)
  expect_equal(
    result$conf.low,
    as.numeric(stats::plogis(reference$fit - critical * reference$se.fit)),
    tolerance = 1e-4
  )
  expect_equal(
    result$conf.high,
    as.numeric(stats::plogis(reference$fit + critical * reference$se.fit)),
    tolerance = 1e-4
  )

  custom <- ggpredict(fit, terms, condition = condition, vcov = 4 * stats::vcov(fit))
  expect_equal(custom$std.error, 2 * result$std.error)

  no_ci <- ggpredict(fit, terms, condition = condition, ci_level = NA)
  expect_false("conf.low" %in% names(no_ci))
})

test_that("binary multinom predictions retain points for offset and aliased designs", {
  skip_if_not_installed("nnet")
  d <- transform(mtcars, shift = qsec / 2, twin = 2 * wt)
  fits <- list(
    nnet::multinom(am ~ wt + offset(shift), data = d, trace = FALSE),
    nnet::multinom(am ~ wt + twin, data = d, trace = FALSE)
  )

  terms <- "wt [2, 3]"
  for (fit in fits) {
    grid <- data_grid(fit, terms)
    result <- ggpredict(fit, terms)
    expect_equal(result$predicted, as.numeric(stats::predict(fit, grid, type = "probs")))
    expect_false("conf.low" %in% names(result))
  }
})
