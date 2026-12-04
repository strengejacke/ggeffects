test_that("raw observations preserve prediction dodging for numeric groups", {
  skip_if_not_installed("ggplot2")

  data <- data.frame(
    x = factor(rep(c("A", "B"), each = 12)),
    g = rep(seq(8, 12, length.out = 12), 2)
  )
  data$y <- 2 + as.integer(data$x) + 0.5 * data$g + rep(c(-0.1, 0.1), 12)
  model <- lm(y ~ x + g, data = data)
  predictions <- predict_response(
    model,
    terms = c("x", "g [9,11]"),
    verbose = FALSE
  )
  built <- ggplot2::ggplot_build(plot(
    predictions,
    show_data = TRUE,
    connect_lines = TRUE,
    jitter = 0,
    dodge = 0.6,
    verbose = FALSE
  ))

  positions <- lapply(built$data[2:4], function(layer) {
    sort(as.numeric(layer$x))
  })
  expected <- c(0.85, 1.15, 1.85, 2.15)
  expect_equal(positions, rep(list(expected), 3L), tolerance = 1e-8)
  expect_identical(as.numeric(built$data[[1L]]$x), as.numeric(data$x))
  expect_false(built$plot$scales$get_scales("colour")$is_discrete())
})
