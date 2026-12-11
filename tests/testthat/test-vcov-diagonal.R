test_that("vcov can return just the prediction variances", {
  model <- lm(mpg ~ wt + factor(am), data = mtcars)
  prediction <- predict_response(model, c("wt [2,3,4]", "am"))
  full <- vcov(prediction)

  expect_equal(dim(full), c(nrow(prediction), nrow(prediction)))
  expect_equal(vcov(prediction, diagonal = TRUE), diag(full))
})

test_that("diagonal prediction variances support clustered covariance", {
  skip_if_not_installed("sandwich")

  model <- lm(mpg ~ wt + factor(am), data = mtcars)
  terms <- c("wt [2,3,4]", "am")
  args <- list(cluster = ~ cyl)
  prediction <- predict_response(model, terms, vcov = sandwich::vcovCL, vcov_args = args)
  full <- vcov(prediction, vcov = sandwich::vcovCL, vcov_args = args)
  variances <- vcov(prediction, vcov = sandwich::vcovCL, vcov_args = args, diagonal = TRUE)

  expect_equal(variances, diag(full))
  expect_equal(unname(sqrt(variances)), prediction$std.error)
})
