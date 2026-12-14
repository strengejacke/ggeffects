skip_on_cran()
skip_if_not_installed("ggplot2")
skip_if_not_installed("datawizard")

# #82: distribution of the x-axis predictor below the predictions
layer_data <- function(p, geom = "GeomRect") {
  is_geom <- vapply(p$layers, function(l) inherits(l$geom, geom), logical(1))
  list(n = sum(is_geom), data = if (any(is_geom)) ggplot2::ggplot_build(p)$data[[which(is_geom)[1]]])
}
rect_data <- function(p) layer_data(p, "GeomRect")

test_that("show_x_distribution adds histogram bars scaled to the y range", {
  set.seed(82)
  d <- data.frame(x = rnorm(300))
  d$y <- 0.5 * d$x + rnorm(300)
  m <- lm(y ~ x, data = d)
  pr <- predict_response(m, "x [all]")

  expect_identical(rect_data(plot(pr))$n, 0L)
  p <- plot(pr, show_x_distribution = TRUE, x_distribution_args = list(bins = 10, height = 0.2))
  r <- rect_data(p)
  expect_identical(r$n, 1L)
  rd <- r$data
  # one bar per non-empty bin, bins tile the range of the raw data
  expect_lte(nrow(rd), 10)
  expect_equal(min(rd$xmin), min(pr$x), tolerance = 1e-8)
  expect_equal(max(rd$xmax), max(pr$x), tolerance = 1e-8)
  # the band lies below the plotted range: the highest bar ends at the lowest
  # plotted value and is 20% of the y range high
  y_range <- range(c(pr$predicted, pr$conf.low, pr$conf.high))
  expect_equal(unique(rd$ymin), y_range[1] - 0.2 * diff(y_range), tolerance = 1e-8)
  expect_equal(max(rd$ymax), y_range[1], tolerance = 1e-8)
  # bar heights are proportional to the counts per bin
  breaks <- seq(min(d$x), max(d$x), length.out = 11)
  counts <- as.vector(table(findInterval(d$x, breaks, rightmost.closed = TRUE, all.inside = TRUE)))
  heights <- rd$ymax - rd$ymin
  expect_equal(heights / max(heights), counts / max(counts), tolerance = 1e-8)
  # the y-axis is extended downwards
  expect_lte(
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y.range[1],
    y_range[1] - 0.2 * diff(y_range)
  )
})

test_that("show_x_distribution respects a restricted x-range", {
  data(efc, package = "ggeffects")
  m <- lm(neg_c_7 ~ barthtot, data = efc)
  pr <- predict_response(m, "barthtot [0:50]")
  p <- plot(pr, show_x_distribution = TRUE, x_distribution_args = list(bins = 10))
  rd <- rect_data(p)$data
  expect_equal(min(rd$xmin), 0, tolerance = 1e-8)
  expect_equal(max(rd$xmax), 50, tolerance = 1e-8)
  x_range <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x.range
  expect_lte(x_range[2], 55)
  expect_gte(x_range[1], -5)
  raw <- model.frame(m)$barthtot
  raw <- raw[raw <= 50]
  counts <- as.vector(table(findInterval(raw, seq(0, 50, length.out = 11), rightmost.closed = TRUE)))
  heights <- rd$ymax - rd$ymin
  expect_equal(heights / max(heights), counts / max(counts), tolerance = 1e-8)
})

test_that("show_x_distribution = 'density' draws a ribbon per group", {
  data(efc, package = "ggeffects")
  efc$c172code <- datawizard::to_factor(efc$c172code)
  m <- lm(neg_c_7 ~ barthtot * c172code, data = efc)
  pr <- predict_response(m, c("barthtot", "c172code"))
  p <- plot(pr, show_x_distribution = "density")
  expect_identical(rect_data(p)$n, 0L)
  built <- ggplot2::ggplot_build(p)$data
  is_dens <- vapply(p$layers, function(l) inherits(l$geom, "GeomRibbon") && "cell" %in% names(l$data), logical(1))
  expect_identical(sum(is_dens), 1L)
  rb <- built[[which(is_dens)]]
  expect_length(unique(rb$fill), 3L)
  y_range <- range(c(pr$predicted, pr$conf.low, pr$conf.high))
  expect_equal(max(rb$ymax), y_range[1], tolerance = 1e-8)
  expect_equal(min(rb$ymin), y_range[1] - 0.15 * diff(y_range), tolerance = 1e-8)
  expect_gte(min(rb$x), min(pr$x))
  expect_lte(max(rb$x), max(pr$x))
  p <- plot(predict_response(lm(neg_c_7 ~ barthtot, data = efc), "barthtot"), show_x_distribution = "density")
  expect_true(any(vapply(p$layers, function(l) "cell" %in% names(l$data), logical(1))))
})

test_that("show_x_distribution uses grey levels with colors = 'bw'", {
  data(efc, package = "ggeffects")
  efc$c172code <- datawizard::to_factor(efc$c172code)
  m <- lm(neg_c_7 ~ barthtot * c172code, data = efc)
  pr <- predict_response(m, c("barthtot", "c172code"))
  rd <- rect_data(plot(pr, show_x_distribution = TRUE, colors = "bw"))$data
  expect_length(unique(rd$fill), 3L)
})

test_that("show_x_distribution draws bars per group and facet", {
  data(efc, package = "ggeffects")
  efc$c172code <- datawizard::to_factor(efc$c172code)
  efc$c161sex <- datawizard::to_factor(efc$c161sex)
  m <- lm(neg_c_7 ~ barthtot * c172code + c161sex, data = efc)

  pr <- predict_response(m, c("barthtot", "c172code"))
  rd <- rect_data(plot(pr, show_x_distribution = TRUE, x_distribution_args = list(bins = 8)))$data
  # one fill colour per group, bars of the groups are side by side in a bin
  expect_length(unique(rd$fill), 3L)
  expect_length(unique(round(rd$xmax - rd$xmin, 8)), 1L)
  bin_width <- diff(range(efc$barthtot, na.rm = TRUE)) / 8
  expect_equal(unique(round(rd$xmax - rd$xmin, 8)), bin_width / 3, tolerance = 1e-6)
  # the highest bar over all groups has the maximal height
  y_range <- range(c(pr$predicted, pr$conf.low, pr$conf.high))
  expect_equal(max(rd$ymax - rd$ymin), 0.15 * diff(y_range), tolerance = 1e-8)

  # groups shown as facets: bars have the full bin width
  rd <- rect_data(plot(pr, facets = TRUE, show_x_distribution = TRUE, x_distribution_args = list(bins = 8)))$data
  expect_length(unique(rd$PANEL), 3L)
  expect_equal(unique(round(rd$xmax - rd$xmin, 8)), bin_width, tolerance = 1e-6)

  # facets: each panel has its own bars, counts match the raw data per group and sex
  pr <- predict_response(m, c("barthtot", "c172code", "c161sex"))
  p <- plot(pr, show_x_distribution = TRUE, x_distribution_args = list(bins = 8))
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
  expect_error(plot(pr, show_x_distribution = TRUE, x_distribution_args = list(bins = 0)), regex = "bins")
  expect_error(plot(pr, show_x_distribution = TRUE, x_distribution_args = list(height = 2)), regex = "height")
  expect_error(plot(pr, show_x_distribution = TRUE, x_distribution_args = list(width = 2)), regex = "named list")
  expect_error(plot(pr, show_x_distribution = "violin"), regex = "histogram")
})

# the band lies below raw data and partial residuals as plotted
point_range <- function(p) {
  b <- ggplot2::ggplot_build(p)
  is_pt <- vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1))
  range(unlist(lapply(b$data[is_pt], function(d) d$y)), na.rm = TRUE)
}

test_that("show_x_distribution lies below raw data of a factor binary response", {
  data(efc, package = "ggeffects")
  d <- efc[stats::complete.cases(efc[, c("neg_c_7", "barthtot")]), ]
  d$yf <- factor(ifelse(d$neg_c_7 > 12, "high", "low"))
  m <- glm(yf ~ barthtot, data = d, family = binomial())
  p <- plot(predict_response(m, "barthtot"), show_data = TRUE, show_x_distribution = TRUE)
  expect_lte(max(rect_data(p)$data$ymax), point_range(p)[1] + 1e-8)
})

test_that("show_x_distribution lies below partial residuals", {
  data(efc, package = "ggeffects")
  m <- lm(neg_c_7 ~ barthtot + c12hour, data = efc)
  p <- plot(predict_response(m, "barthtot"), show_residuals = TRUE, show_x_distribution = TRUE)
  expect_lte(max(rect_data(p)$data$ymax), point_range(p)[1] + 1e-8)
})

test_that("show_x_distribution is sized from the rescaled raw data of an offset model", {
  set.seed(759)
  d <- data.frame(x = rnorm(200), expo = runif(200, 1, 20))
  d$y <- rpois(200, d$expo * exp(0.2 + 0.3 * d$x))
  m <- glm(y ~ x + offset(log(expo)), data = d, family = poisson())
  p <- plot(
    predict_response(m, "x", condition = c(expo = 1)),
    show_data = TRUE, show_x_distribution = TRUE
  )
  b <- ggplot2::ggplot_build(p)
  is_rect <- vapply(p$layers, function(l) inherits(l$geom, "GeomRect"), logical(1))
  vals <- unlist(lapply(b$data[!is_rect], function(l) unlist(l[intersect(names(l), c("y", "ymin", "ymax"))])))
  lo <- min(vals[vals > min(b$data[is_rect][[1]]$ymin)])
  hi <- max(vals)
  rd <- b$data[is_rect][[1]]
  # default height of the band is 15% of the plotted y-range
  expect_equal(max(rd$ymax), lo, tolerance = 1e-8)
  expect_equal(unique(rd$ymin), lo - 0.15 * (hi - lo), tolerance = 1e-8)
})

test_that("show_x_distribution lies below collapsed random effects data", {
  skip_if_not_installed("lme4")
  data(efc, package = "ggeffects")
  m <- lme4::lmer(neg_c_7 ~ barthtot + (1 | e15relat), data = efc)
  p <- plot(predict_response(m, "barthtot"), collapse_group = TRUE, show_x_distribution = TRUE)
  expect_lte(max(rect_data(p)$data$ymax), point_range(p)[1] + 1e-8)
})

test_that("show_x_distribution lies below vertically jittered points", {
  data(efc, package = "ggeffects")
  set.seed(759)
  efc$yi <- as.integer(efc$neg_c_7 > 12)
  m <- glm(yi ~ barthtot, data = efc, family = binomial())
  p <- plot(
    predict_response(m, "barthtot"),
    show_data = TRUE, jitter = 0.2, show_x_distribution = TRUE
  )
  expect_lte(max(rect_data(p)$data$ymax), point_range(p)[1] + 1e-8)
})
