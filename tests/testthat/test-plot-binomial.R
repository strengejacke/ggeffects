test_that("grouped binomial plots use observed proportions and ranges", {
  skip_if_not_installed("ggplot2")

  data <- data.frame(
    x = c(1, 2, 3, 4, 8, 9, 10, 11),
    group = factor(rep(c("a", "b"), each = 4)),
    successes = c(1, 3, 0, 4, 1, 3, 4, 7),
    trials = c(8, 8, 0, 8, 10, 10, 10, 10)
  )
  model <- glm(cbind(successes, trials - successes) ~ x + group, data = data, family = binomial())
  predictions <- predict_response(model, c("x [all]", "group"))

  expected <- c(1 / 8, 3 / 8, NA_real_, 4 / 8, 1 / 10, 3 / 10, 4 / 10, 7 / 10)
  expect_identical(attr(predictions, "rawdata")$response, expected)

  p <- plot(predictions, show_data = TRUE, limit_range = TRUE, show_ci = FALSE, jitter = 0)
  observed_layer <- which(vapply(p$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))
  expect_length(observed_layer, 1L)
  observed <- ggplot2::ggplot_build(p)$data[[observed_layer]]$y
  expect_identical(observed[!is.na(observed)], expected[!is.na(expected)])

  displayed <- as.data.frame(p$data)
  keep <- !is.na(displayed$x)
  ranges <- lapply(split(displayed$x[keep], displayed$group[keep]), range)
  expect_identical(ranges, list(a = c(1, 4), b = c(8, 11)))
})
