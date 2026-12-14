skip_on_cran()
skip_if_not_installed("emmeans")

# test = NULL with a numeric focal term: slopes, and contrasts of slopes
test_that("test_predictions(test = NULL) for numeric focal terms", {
  m <- lm(Sepal.Length ~ Petal.Length * Species, data = iris)
  slopes <- vapply(
    split(iris, iris$Species),
    function(d) unname(coef(lm(Sepal.Length ~ Petal.Length, data = d))[2]),
    numeric(1)
  )

  # single numeric focal term: average slope over the levels of Species
  out <- test_predictions(predict_response(m, "Petal.Length"), test = NULL, verbose = FALSE)
  expect_equal(out$Slope, mean(slopes), tolerance = 1e-6, ignore_attr = TRUE)

  # with by: one slope per level
  out <- test_predictions(m, "Petal.Length", by = "Species", test = NULL, verbose = FALSE)
  expect_equal(out$Slope, unname(slopes), tolerance = 1e-6, ignore_attr = TRUE)

  # with a second focal term: slope of each level minus the average slope
  out <- test_predictions(m, c("Petal.Length", "Species"), test = NULL, verbose = FALSE)
  expect_equal(out$Contrast, unname(slopes - mean(slopes)), tolerance = 1e-6, ignore_attr = TRUE)
})
