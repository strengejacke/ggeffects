skip_on_cran()
skip_if_not_installed("ggplot2")

legend_labels <- function(p) {
  ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")$get_labels()
}

test_that("plot() can show slopes of linear associations", {
  m <- lm(mpg ~ hp * drat, data = mtcars)
  out <- predict_response(m, c("hp", "drat [3, 4]"))
  b <- coef(m)
  slopes <- b[["hp"]] + b[["hp:drat"]] * c(3, 4)

  # default is unchanged
  expect_identical(legend_labels(plot(out)), c("3", "4"))

  labels <- legend_labels(plot(out, show_slope = TRUE))
  expect_identical(labels, sprintf("%s (b = %.2f)", c("3", "4"), slopes))

  # raw data still matches the groups
  expect_no_error(ggplot2::ggplot_build(plot(out, show_slope = TRUE, show_data = TRUE)))
})

test_that("plot(show_slope = TRUE) skips non-linear predictions and factors", {
  m <- glm(am ~ hp * wt, data = mtcars, family = binomial())
  out <- predict_response(m, c("hp", "wt [2, 3]"))
  expect_message(p <- plot(out, show_slope = TRUE), "linear")
  expect_identical(legend_labels(p), legend_labels(plot(out)))

  m <- lm(mpg ~ factor(cyl) * hp, data = mtcars)
  out <- predict_response(m, c("cyl", "hp [100, 200]"))
  expect_message(plot(out, show_slope = TRUE), "numeric")
})

test_that("plot(show_slope = TRUE) works with partial residuals and named colors", {
  m <- lm(mpg ~ hp * drat, data = mtcars)
  out <- predict_response(m, c("hp", "drat [3, 4]"))
  b <- coef(m)
  new_labels <- sprintf("%s (b = %.2f)", c("3", "4"), b[["hp"]] + b[["hp:drat"]] * c(3, 4))

  p <- plot(out, show_slope = TRUE, show_residuals = TRUE)
  expect_no_error(ggplot2::ggplot_build(p))
  expect_identical(legend_labels(p), new_labels)

  # named colors refer to the original group values
  p <- plot(out, show_slope = TRUE, colors = c("3" = "red", "4" = "blue"))
  built <- ggplot2::ggplot_build(p)
  expect_setequal(unique(built$data[[1]]$colour), c("red", "blue"))
})

test_that("plot(show_slope = TRUE) does not round small slopes to zero", {
  set.seed(1)
  d <- data.frame(income = runif(300, 0, 1e5), g = rep(c(0, 1), 150))
  d$y <- 1 + 4e-05 * d$income + 2e-05 * d$income * d$g + rnorm(300)
  m <- lm(y ~ income * g, data = d)
  out <- predict_response(m, c("income", "g [0, 1]"))
  labels <- legend_labels(plot(out, show_slope = TRUE))
  expect_false(any(grepl("b = 0.00", labels, fixed = TRUE)))
  expect_match(labels[1], "e-05", fixed = TRUE)
})
