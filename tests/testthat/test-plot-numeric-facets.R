test_that("raw data stay in their numeric prediction facets", {
  skip_if_not_installed("ggplot2")

  data <- expand.grid(
    x = 1:4,
    group = factor(c("a", "b")),
    level = c(0.5, 1, 1.5),
    panel = c(2, 3, 4)
  )
  data$y <- seq_len(nrow(data))
  fit <- lm(y ~ x * group * level * panel, data = data)

  predictions <- ggpredict(fit, c("x", "group", "level [0.5,1.5]"))
  built <- ggplot2::ggplot_build(plot(predictions, show_data = TRUE, jitter = 0, verbose = FALSE))
  layout <- built$layout$layout
  points <- built$data[[1]]
  expect_setequal(as.character(layout$facet), c("level = 0.5", "level = 1.5"))
  for (value in c(0.5, 1.5)) {
    panel_id <- layout$PANEL[layout$facet == paste("level =", value)]
    expect_equal(sort(points$y[points$PANEL == panel_id]), data$y[data$level == value])
  }

  predictions <- ggpredict(fit, c("x", "group", "level [0.5,1.5]", "panel [2,4]"))
  built <- ggplot2::ggplot_build(plot(predictions, show_data = TRUE, jitter = 0, verbose = FALSE))
  layout <- built$layout$layout
  points <- built$data[[1]]
  expect_equal(nrow(layout), 4L)
  for (level in c(0.5, 1.5)) {
    for (panel in c(2, 4)) {
      panel_id <- layout$PANEL[layout$facet == paste("level =", level) &
        layout$panel == paste("panel =", panel)]
      expect_equal(sort(points$y[points$PANEL == panel_id]), data$y[data$level == level & data$panel == panel])
    }
  }
})
