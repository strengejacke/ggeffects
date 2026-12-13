test_that("pool_predictions keeps link-scale SEs for empirical logistic predictions", {
  skip_if_not_installed("marginaleffects")

  models <- list(
    glm(vs ~ wt + factor(am), data = mtcars, family = binomial()),
    glm(vs ~ wt + factor(am), data = mtcars[-1, ], family = binomial())
  )
  predictions <- lapply(models, predict_response, terms = "wt [2.5,3]", margin = "empirical")

  variables <- list(wt = c(2.5, 3))
  link <- lapply(models, function(model) {
    marginaleffects::avg_predictions(model, variables = variables, type = "link")
  })
  response <- marginaleffects::avg_predictions(models[[1]], variables = variables, type = "invlink(link)")

  expect_equal(predictions[[1]]$predicted, response$estimate)
  expect_equal(predictions[[1]]$conf.low, response$conf.low)
  expect_equal(predictions[[1]]$conf.high, response$conf.high)
  expect_equal(predictions[[1]]$std.error, link[[1]]$std.error)
  expect_equal(predictions[[2]]$std.error, link[[2]]$std.error)

  eta <- vapply(link, function(x) x$estimate, numeric(2))
  se <- vapply(link, function(x) x$std.error, numeric(2))
  pooled_eta <- rowMeans(eta)
  pooled_se <- sqrt(rowMeans(se^2) + (1 + 1 / length(models)) * apply(eta, 1, stats::var))
  half_width <- stats::qnorm(0.975) * pooled_se
  pooled <- pool_predictions(predictions)

  expect_equal(pooled$predicted, stats::plogis(pooled_eta))
  expect_equal(pooled$std.error, pooled_se)
  expect_equal(pooled$conf.low, stats::plogis(pooled_eta - half_width))
  expect_equal(pooled$conf.high, stats::plogis(pooled_eta + half_width))

  without_ci <- predict_response(models[[1]], "wt [2.5,3]", margin = "empirical", ci_level = NA)
  expect_equal(without_ci$predicted, response$estimate)
  expect_null(without_ci$std.error)
  expect_null(without_ci$conf.low)
})
