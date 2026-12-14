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
