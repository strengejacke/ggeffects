skip_on_os(c("mac", "solaris"))
skip_if_not_installed("ggplot2")

set.seed(1)
d <- data.frame(
  g = sample(c(-0.5, 0.5), 200, replace = TRUE),
  e = sample(c(-0.5, 0.5), 200, replace = TRUE)
)
d$y <- 1 + d$g * 0.5 + d$e * 0.3 + d$g * d$e * 0.4 + rnorm(200)
m <- lm(y ~ g * e, data = d)
pr <- predict_response(m, c("g [-0.5, 0.5]", "e [-0.5, 0.5]"))
geoms <- function(p) vapply(p$layers, function(l) class(l$geom)[1], character(1))

test_that("numeric x is drawn as a line by default", {
  expect_identical(unname(geoms(plot(pr))), c("GeomLine", "GeomRibbon"))
})

test_that("discrete_x draws points with error bars and discrete labels", {
  p <- plot(pr, discrete_x = TRUE)
  expect_identical(unname(geoms(p)), c("GeomPoint", "GeomErrorbar"))
  b <- ggplot2::ggplot_build(p)
  scale_x <- b$layout$panel_scales_x[[1]]
  expect_identical(scale_x$get_labels(), c("-0.5", "0.5"))
  expect_equal(sort(unique(b$data[[1]]$x)), c(0.9375, 1.0625, 1.9375, 2.0625))
})

test_that("discrete_x maps raw data to the same positions", {
  p <- plot(pr, discrete_x = TRUE, show_data = TRUE, verbose = FALSE)
  b <- ggplot2::ggplot_build(p)
  raw_x <- unique(b$data[[1]]$x)
  expect_true(all(raw_x %in% c(1, 2)))
  expect_identical(b$layout$panel_scales_x[[1]]$get_labels(), c("-0.5", "0.5"))
})

test_that("discrete_x works with a single focal term", {
  pr1 <- predict_response(m, "g [-0.5, 0.5]")
  p <- plot(pr1, discrete_x = TRUE)
  expect_identical(unname(geoms(p)), c("GeomPoint", "GeomErrorbar"))
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("discrete_x is passed on by plot() of a list of predictions", {
  pl <- ggpredict(m, "g [-0.5, 0.5]")
  all_pr <- structure(list(g = pl, e = ggpredict(m, "e [-0.5, 0.5]")), class = c("ggalleffects", "list"))
  out <- plot(all_pr, discrete_x = TRUE)
  expect_identical(unname(geoms(out[[1]])), c("GeomPoint", "GeomErrorbar"))
})
