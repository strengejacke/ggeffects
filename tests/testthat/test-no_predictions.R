test_that("ggpredict, models without predictions", {
  m <- aov(yield ~ N * P + Error(block), data = npk)
  expect_warning(ggpredict(m, "N"), regex = "Could not compute predictions")
  pr <- suppressWarnings(ggpredict(m, "N"))
  expect_identical(pr$predicted, c(NA_real_, NA_real_))
  expect_identical(as.character(pr$x), c("0", "1"))
  expect_output(print(pr), regex = "0 |          \n1 |          \n", fixed = TRUE)
  # contrasts do not need the predictions
  skip_if_not_installed("emmeans")
  out <- test_predictions(pr)
  expect_equal(out$Contrast, -5.61667, tolerance = 1e-4)
})
