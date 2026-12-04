test_that("plot can sort categorical levels by their median predictions", {
  skip_if_not_installed("ggplot2")

  data <- data.frame(
    focal = factor(
      rep(c("small", "large", "medium"), each = 6),
      levels = c("small", "large", "medium")
    ),
    group = factor(rep(c("a", "b", "c"), each = 2, times = 3)),
    y = c(1, 2, 3, 4, 5, 6, -70, -69, 10, 11, 12, 13, 6, 7, 7, 8, 8, 9)
  )
  fit <- stats::lm(y ~ focal * group, data = data)
  predictions <- predict_response(fit, c("focal", "group"))

  default <- plot(predictions, show_ci = FALSE)
  ascending <- plot(predictions, sort = "ascending", show_data = TRUE, show_ci = FALSE, verbose = FALSE)
  descending <- plot(predictions, sort = "descending", show_ci = FALSE)

  expect_identical(default$scales$get_scales("x")$labels, c("small", "large", "medium"))
  expect_identical(ascending$scales$get_scales("x")$labels, c("small", "medium", "large"))
  expect_identical(descending$scales$get_scales("x")$labels, c("large", "medium", "small"))
  expect_identical(
    as.numeric(ascending$data$x),
    as.numeric(match(as.character(predictions$x), c("small", "medium", "large")))
  )
  expect_identical(
    as.numeric(ascending$layers[[1]]$data$x),
    as.numeric(match(as.character(data$focal), c("small", "medium", "large")))
  )
})

test_that("plot keeps numeric focal values in their original positions", {
  skip_if_not_installed("ggplot2")

  fit <- stats::lm(mpg ~ wt, data = mtcars)
  predictions <- predict_response(fit, "wt")
  expect_identical(plot(predictions, sort = "descending")$data$x, plot(predictions)$data$x)
})
