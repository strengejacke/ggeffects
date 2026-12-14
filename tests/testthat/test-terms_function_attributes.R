# strengejacke/sjPlot#851: functions in `terms = "x [fun]"` may use attributes
# of the variable, e.g. the "scaled:center" and "scaled:scale" of `scale()`
skip_on_os(c("mac", "solaris"))

test_that("function in terms can use attributes of the variable", {
  set.seed(851)
  d <- data.frame(x = rnorm(100, 50, 10), g = factor(sample(c("a", "b"), 100, TRUE)))
  d$y <- rpois(100, exp(0.02 * d$x))
  # numeric vector with the attributes of scale(), as in the issue
  d$x_scale <- as.vector(scale(d$x))
  attr(d$x_scale, "scaled:center") <- mean(d$x)
  attr(d$x_scale, "scaled:scale") <- sd(d$x)
  m <- glm(y ~ x_scale + g, data = d, family = poisson())

  # functions in `terms` are looked up in the global environment
  assign("back_transform", function(x) x * attr(x, "scaled:scale") + attr(x, "scaled:center"), envir = globalenv())
  on.exit(rm("back_transform", envir = globalenv()), add = TRUE)
  out <- ggpredict(m, "x_scale [back_transform]")
  expect_gt(nrow(out), 0)
  expect_equal(
    out$x,
    sort(unique(d$x_scale)) * sd(d$x) + mean(d$x),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_equal(.apply_fun_to_values(get("back_transform", envir = globalenv()), d$x_scale), sort(unique(d$x)), tolerance = 1e-8, ignore_attr = TRUE)
})
