skip_on_cran()
skip_if_not_installed("mice", minimum_version = "3.20.0")
skip_if_not_installed("marginaleffects")

test_that("ggeffects, pool comparisons", {
  data("nhanes2", package = "mice")
  set.seed(123)
  imp <- mice::mice(nhanes2, printFlag = FALSE)
  comparisons <- lapply(1:5, function(i) {
    m <- lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
    hypothesis_test(m, "age")
  })
  pool_com <- pool_comparisons(comparisons)
  expect_equal(
    pool_com$Contrast,
    c(4.02305, 5.98694, 1.96389),
    tolerance = 1e-3
  )
  expect_equal(
    pool_com$conf.low,
    c(-1.10989, 1.20642, -2.30554),
    tolerance = 1e-3
  )
})
