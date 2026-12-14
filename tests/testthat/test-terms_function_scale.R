test_that("predictions use the original scale when scale() is part of the formula", {
  d <- mtcars
  m <- lm(mpg ~ scale(hp) + wt, data = d)
  out <- predict_response(m, "hp [100, 150, 200]", verbose = FALSE)
  expected <- predict(m, newdata = data.frame(hp = c(100, 150, 200), wt = mean(d$wt)))
  expect_equal(out$x, c(100, 150, 200), ignore_attr = TRUE)
  expect_equal(out$predicted, unname(expected), tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("functions in terms transform the values of the model term", {
  d <- mtcars
  d$hp_scaled <- as.numeric(scale(d$hp))
  m <- lm(mpg ~ hp_scaled + wt, data = d)
  # the values returned by the function are used as values of `hp_scaled`
  out <- predict_response(m, "hp_scaled [abs]", verbose = FALSE)
  expect_true(all(out$x %in% abs(d$hp_scaled)))
  expected <- predict(m, newdata = data.frame(hp_scaled = out$x, wt = mean(d$wt)))
  expect_equal(out$predicted, unname(expected), tolerance = 1e-4, ignore_attr = TRUE)

  # values on the original scale are converted to the model scale beforehand
  hp_model_scale <- (c(100, 150, 200) - mean(d$hp)) / sd(d$hp)
  out <- predict_response(m, list(hp_scaled = hp_model_scale), verbose = FALSE)
  expected <- predict(m, newdata = data.frame(hp_scaled = hp_model_scale, wt = mean(d$wt)))
  expect_equal(out$x, hp_model_scale, ignore_attr = TRUE)
  expect_equal(out$predicted, unname(expected), tolerance = 1e-4, ignore_attr = TRUE)
})
