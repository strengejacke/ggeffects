skip_on_cran()
skip_if_not_installed("earth")
skip_if_not(
  isTRUE(tryCatch(insight::is_model_supported(earth::earth(mpg ~ wt, mtcars)), error = function(e) FALSE)),
  "insight version without earth support"
)

test_that("ggpredict, earth (gaussian)", {
  m <- earth::earth(Sepal.Length ~ Sepal.Width + Species, iris)
  out <- ggpredict(m, "Sepal.Width [2.5, 3, 3.5]")
  nd <- data.frame(Sepal.Width = c(2.5, 3, 3.5), Species = "setosa", stringsAsFactors = TRUE)
  expect_equal(out$predicted, as.vector(predict(m, newdata = nd)), tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("ggpredict, earth (binomial glm)", {
  set.seed(1)
  d <- data.frame(x = rnorm(300))
  d$y <- rbinom(300, 1, plogis(d$x))
  m <- earth::earth(y ~ x, d, glm = list(family = binomial))
  out <- ggpredict(m, "x [-1, 0, 1]")
  expect_equal(
    out$predicted,
    as.vector(predict(m, newdata = data.frame(x = c(-1, 0, 1)), type = "response")),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
})
