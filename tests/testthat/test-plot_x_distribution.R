skip_on_cran()
skip_if_not_installed("ggplot2")
skip_if_not_installed("datawizard")

# #82: distribution of the x-axis predictor below the predictions
rect_data <- function(p) {
  is_rect <- vapply(p$layers, function(l) inherits(l$geom, "GeomRect"), logical(1))
  list(n = sum(is_rect), data = if (any(is_rect)) ggplot2::ggplot_build(p)$data[[which(is_rect)]])
}

test_that("show_x_distribution adds histogram bars scaled to the y range", {
  set.seed(82)
  d <- data.frame(x = rnorm(300))
  d$y <- 0.5 * d$x + rnorm(300)
  m <- lm(y ~ x, data = d)
  pr <- predict_response(m, "x [all]")

  expect_identical(rect_data(plot(pr))$n, 0L)
  p <- plot(pr, show_x_distribution = TRUE, x_distribution_bins = 10, x_distribution_height = 0.2)
  r <- rect_data(p)
  expect_identical(r$n, 1L)
  rd <- r$data
  # one bar per non-empty bin, bins tile the range of the raw data
  expect_lte(nrow(rd), 10)
  expect_equal(min(rd$xmin), min(d$x), tolerance = 1e-8)
  expect_equal(max(rd$xmax), max(d$x), tolerance = 1e-8)
  # bars start at the lowest plotted value, the highest bar fills 20% of the y range
  y_range <- range(c(pr$predicted, pr$conf.low, pr$conf.high))
  expect_equal(unique(rd$ymin), y_range[1], tolerance = 1e-8)
  expect_equal(max(rd$ymax) - y_range[1], 0.2 * diff(y_range), tolerance = 1e-8)
  # bar heights are proportional to the counts per bin
  counts <- as.vector(table(cut(d$x, seq(min(d$x), max(d$x), length.out = 11), include.lowest = TRUE)))
  counts <- counts[counts > 0]
  heights <- rd$ymax - rd$ymin
  expect_equal(heights / max(heights), counts / max(counts), tolerance = 1e-8)
  # bars lie inside the y range of the plot
  expect_lte(max(rd$ymax), max(y_range))
})

test_that("show_x_distribution draws bars per group and facet", {
  data(efc, package = "ggeffects")
  efc$c172code <- datawizard::to_factor(efc$c172code)
  efc$c161sex <- datawizard::to_factor(efc$c161sex)
  m <- lm(neg_c_7 ~ barthtot * c172code + c161sex, data = efc)

  pr <- predict_response(m, c("barthtot", "c172code"))
  rd <- rect_data(plot(pr, show_x_distribution = TRUE, x_distribution_bins = 8))$data
  # one fill colour per group, bars of the groups are side by side in a bin
  expect_length(unique(rd$fill), 3L)
  expect_length(unique(round(rd$xmax - rd$xmin, 8)), 1L)
  bin_width <- diff(range(efc$barthtot, na.rm = TRUE)) / 8
  expect_equal(unique(round(rd$xmax - rd$xmin, 8)), bin_width / 3, tolerance = 1e-6)
  # the highest bar over all groups has the maximal height
  y_range <- range(c(pr$predicted, pr$conf.low, pr$conf.high))
  expect_equal(max(rd$ymax) - y_range[1], 0.15 * diff(y_range), tolerance = 1e-8)

  # facets: each panel has its own bars, counts match the raw data per group and sex
  pr <- predict_response(m, c("barthtot", "c172code", "c161sex"))
  p <- plot(pr, show_x_distribution = TRUE, x_distribution_bins = 8)
  rd <- rect_data(p)$data
  expect_length(unique(rd$PANEL), 2L)
  raw <- attr(pr, "rawdata")
  raw <- raw[!is.na(raw$x), ]
  bins <- findInterval(raw$x, seq(min(raw$x), max(raw$x), length.out = 9), rightmost.closed = TRUE)
  facet_levels <- levels(factor(raw$facet))
  for (i in seq_along(facet_levels)) {
    sub <- raw$facet == facet_levels[i]
    # number of non-empty (group, bin) cells equals number of bars in the panel
    expected <- nrow(unique(data.frame(g = raw$group[sub], b = bins[sub])))
    expect_identical(nrow(rd[rd$PANEL == i, ]), expected)
  }
  # the panels differ, i.e. the same histogram is not repeated in each panel
  expect_false(isTRUE(all.equal(
    sort(rd$ymax[rd$PANEL == 1]), sort(rd$ymax[rd$PANEL == 2])
  )))
})

test_that("show_x_distribution informs when no histogram can be drawn", {
  data(efc, package = "ggeffects")
  efc$c172code <- datawizard::to_factor(efc$c172code)
  m <- lm(neg_c_7 ~ barthtot + c172code, data = efc)

  # factor on the x-axis
  expect_message(
    plot(predict_response(m, "c172code"), show_x_distribution = TRUE),
    regex = "numeric variable"
  )
  p <- suppressMessages(plot(predict_response(m, "c172code"), show_x_distribution = TRUE))
  expect_identical(rect_data(p)$n, 0L)
  expect_silent(plot(predict_response(m, "c172code"), show_x_distribution = TRUE, verbose = FALSE))

  # log scale
  expect_message(
    plot(predict_response(m, "barthtot"), show_x_distribution = TRUE, log_y = TRUE),
    regex = "log_y"
  )
  p <- suppressMessages(plot(predict_response(m, "barthtot"), show_x_distribution = TRUE, log_y = TRUE))
  expect_identical(rect_data(p)$n, 0L)

  # invalid arguments
  pr <- predict_response(m, "barthtot")
  expect_error(plot(pr, show_x_distribution = TRUE, x_distribution_bins = 0), regex = "x_distribution_bins")
  expect_error(plot(pr, show_x_distribution = TRUE, x_distribution_height = 2), regex = "x_distribution_height")
})
