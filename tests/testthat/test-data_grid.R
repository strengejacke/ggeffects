skip_on_os(c("mac", "solaris"))
test_that("data_grid", {
  data(efc, package = "ggeffects")
  fit <- lm(barthtot ~ c12hour + neg_c_7 + c161sex + c172code, data = efc)

  # defaults
  nd <- new_data(fit, c("c12hour [meansd]", "c161sex"))
  pr <- ggpredict(fit, c("c12hour [meansd]", "c161sex"))
  expect_equal(
    predict(fit, type = "response", newdata = nd),
    pr$predicted[order(pr$group, pr$x)],
    ignore_attr = TRUE,
    tolerance = 1e-4
  )

  # typical = "median"
  nd <- new_data(fit, c("c12hour [meansd]", "c161sex"), typical = "median")
  pr <- ggpredict(fit, c("c12hour [meansd]", "c161sex"), typical = "median")
  expect_equal(
    predict(fit, type = "response", newdata = nd),
    pr$predicted[order(pr$group, pr$x)],
    ignore_attr = TRUE,
    tolerance = 1e-4
  )

  # condition
  nd <- new_data(fit, c("c12hour [meansd]", "c161sex"), condition = c(c172code = 1))
  pr <- ggpredict(fit, c("c12hour [meansd]", "c161sex"), condition = c(c172code = 1))
  expect_equal(
    predict(fit, type = "response", newdata = nd),
    pr$predicted[order(pr$group, pr$x)],
    ignore_attr = TRUE,
    tolerance = 1e-4
  )
})

test_that("data_grid, values that have the name of a function", {
  set.seed(123)
  d <- data.frame(y = rnorm(60), f = factor(rep(c("a", "c", "t"), 20)))
  d$ch <- as.character(d$f)
  d$x <- rep(1:3, 20)

  for (v in c("f", "ch")) {
    m <- lm(reformulate(v, "y"), d)
    for (values in list("c", "t", c("a", "c"))) {
      out <- ggpredict(m, sprintf("%s [%s]", v, toString(values)))
      expect_identical(as.character(out$x), values)
      nd <- setNames(data.frame(values), v)
      expect_equal(out$predicted, unname(predict(m, nd)), tolerance = 1e-5)
    }
  }

  # functions still transform numeric values
  m <- lm(y ~ x, d)
  out <- ggpredict(m, "x [exp]")
  expect_equal(out$x, exp(1:3), tolerance = 1e-5)
  out <- ggpredict(m, "x [mean]")
  expect_equal(out$x, 2, tolerance = 1e-5)
})
