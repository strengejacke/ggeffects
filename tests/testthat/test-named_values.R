skip_on_os(c("mac", "solaris"))

# named values are used as group labels (#229)

test_that("ggpredict, named values from function are used as group labels", {
  fit <- lm(mpg ~ hp * drat, data = mtcars)
  # user-defined functions must be found in the global environment
  assign("ZZZ", function(x) c(low = median(x) - 1, high = median(x) + 1), envir = globalenv())
  on.exit(rm("ZZZ", envir = globalenv()))
  out <- ggpredict(fit, c("hp [50, 100]", "drat [ZZZ]"), verbose = FALSE)
  expect_s3_class(out$group, "factor")
  expect_identical(levels(out$group), c("low", "high"))
  expect_identical(
    as.character(out$group),
    rep(c("low", "high"), 2)
  )
  # predictions are not affected
  ref <- ggpredict(fit, c("hp [50, 100]", "drat [2.695, 4.695]"), verbose = FALSE)
  expect_equal(out$predicted, ref$predicted, tolerance = 1e-5)
  expect_identical(levels(ref$group), c("2.695", "4.695"))
})

test_that("ggpredict, named values from vector are used as group labels", {
  fit <- lm(mpg ~ hp * drat, data = mtcars)
  CCC <- c(zap = 4, O = 3)
  out <- ggpredict(fit, c("hp [50, 100]", "drat [CCC]"), verbose = FALSE)
  # levels are ordered by value, not by position in the vector
  expect_identical(levels(out$group), c("O", "zap"))
  ref <- ggpredict(fit, c("hp [50, 100]", "drat [3, 4]"), verbose = FALSE)
  expect_equal(out$predicted, ref$predicted, tolerance = 1e-5)
  expect_identical(
    as.character(out$group),
    c("O", "zap", "O", "zap")
  )
})

test_that("ggpredict, named values in list terms are used as group labels", {
  fit <- lm(mpg ~ hp * drat, data = mtcars)
  out <- ggpredict(
    fit,
    list(hp = c(50, 100), drat = c(lo = 3, hi = 4)),
    verbose = FALSE
  )
  expect_identical(levels(out$group), c("lo", "hi"))
})

test_that("ggpredict, named values are used for facets", {
  fit <- lm(mpg ~ hp * drat * wt, data = mtcars)
  w <- c(light = 2, heavy = 4)
  out <- ggpredict(fit, c("hp [50, 100]", "drat [3, 4]", "wt [w]"), verbose = FALSE)
  expect_identical(levels(out$group), c("3", "4"))
  expect_identical(levels(out$facet), c("light", "heavy"))
})

test_that("ggpredict, unnamed values keep numeric labels", {
  fit <- lm(mpg ~ hp * drat, data = mtcars)
  v <- c(3, 4)
  assign("fun", function(x) c(median(x) - 1, median(x) + 1), envir = globalenv())
  on.exit(rm("fun", envir = globalenv()))
  out1 <- ggpredict(fit, c("hp [50, 100]", "drat [v]"), verbose = FALSE)
  out2 <- ggpredict(fit, c("hp [50, 100]", "drat [fun]"), verbose = FALSE)
  out3 <- ggpredict(fit, c("hp [50, 100]", "drat [3, 4]"), verbose = FALSE)
  expect_identical(levels(out1$group), c("3", "4"))
  expect_identical(levels(out2$group), c("2.695", "4.695"))
  expect_identical(levels(out3$group), c("3", "4"))
  expect_equal(out1$predicted, out3$predicted, tolerance = 1e-5)
})

test_that("ggpredict, partial names use values as labels", {
  fit <- lm(mpg ~ hp * drat, data = mtcars)
  v <- c(low = 3, 4)
  out <- ggpredict(fit, c("hp [50, 100]", "drat [v]"), verbose = FALSE)
  expect_identical(levels(out$group), c("low", "4"))
})

test_that("plot, named group values are used in legend and with raw data", {
  skip_if_not_installed("ggplot2")
  fit <- lm(mpg ~ hp * drat, data = mtcars)
  v <- c(low = 3, high = 4)
  out <- ggpredict(fit, c("hp", "drat [v]"), verbose = FALSE)
  p <- plot(out)
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  expect_identical(
    sort(unique(as.character(p$data$group))),
    c("high", "low")
  )
  expect_s3_class(built, "ggplot_built")
  # raw data and residuals work as for unnamed values
  expect_s3_class(plot(out, show_data = TRUE, verbose = FALSE), "ggplot")
  expect_s3_class(plot(out, show_residuals = TRUE, verbose = FALSE), "ggplot")
})

test_that("predict_response, named values are used as group labels for all margins", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ hp * drat, data = mtcars)
  v <- c(low = 3, high = 4)
  for (margin in c("mean_reference", "mean_mode", "marginalmeans", "empirical", "counterfactual")) {
    out <- predict_response(
      fit,
      c("hp [50, 100]", "drat [v]"),
      margin = margin,
      verbose = FALSE
    )
    expect_identical(levels(out$group), c("low", "high"), info = margin)
    expect_identical(as.character(out$group), rep(c("low", "high"), 2), info = margin)
    # plots with raw data use the numeric values for the color scale
    expect_no_warning(print(plot(out, show_data = TRUE, verbose = FALSE)))
  }
})
