skip_on_cran()
skip_if_not_installed("ggplot2")

geoms <- function(p) {
  unname(vapply(p$layers, function(l) class(l$geom)[1], character(1)))
}

test_that("plot, show_line hides the prediction line", {
  fit <- lm(mpg ~ wt + factor(cyl), data = mtcars)

  # continuous x-axis
  pr <- predict_response(fit, "wt")
  expect_identical(geoms(plot(pr, show_ci = FALSE)), "GeomLine")
  expect_length(plot(pr, show_ci = FALSE, show_line = FALSE)$layers, 0L)
  expect_identical(geoms(plot(pr, show_line = FALSE)), "GeomRibbon")
  expect_identical(geoms(plot(pr)), c("GeomLine", "GeomRibbon"))
  expect_true("GeomPoint" %in% geoms(
    plot(pr, show_line = FALSE, show_data = TRUE, verbose = FALSE)
  ))
  expect_false("GeomLine" %in% geoms(
    plot(pr, show_line = FALSE, show_data = TRUE, verbose = FALSE)
  ))

  # factor x-axis, only error bars remain
  pr <- predict_response(fit, "cyl")
  expect_identical(geoms(plot(pr, show_line = FALSE)), "GeomErrorbar")
  expect_identical(
    geoms(plot(pr, show_line = FALSE, connect_lines = TRUE)),
    "GeomErrorbar"
  )
  expect_true("GeomLine" %in% geoms(plot(pr, connect_lines = TRUE)))
})
