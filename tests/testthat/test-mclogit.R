skip_on_os(c("mac", "solaris"))
skip_if_not_installed("mclogit")

test_that("ggpredict mclogit", {
  data(Transport, package = "mclogit")
  m <- mclogit::mclogit(
    cbind(resp, suburb) ~ distance + cost,
    data = Transport
  )
  out <- predict_response(m, "cost")

  expect_equal(
    out$predicted,
    c(0.5721, 0.42669, 0.00121),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  d <- data_grid(m, "cost")
  d$suburb <- 1
  d$resp <- 1
  expect_equal(
    out$predicted,
    predict(m, newdata = d, type = "response"),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})


test_that("ggpredict mblogit, confidence intervals on the logit scale", {
  m <- mclogit::mblogit(factor(gear) ~ mpg, data = mtcars, trace = FALSE)
  out <- predict_response(m, "mpg [15, 20, 25]")
  expect_true(all(out$conf.low > 0 & out$conf.high < 1))
  nd <- data.frame(mpg = c(15, 20, 25))
  p <- predict(m, newdata = nd, type = "response", se.fit = TRUE)
  idx <- cbind(match(out$x, nd$mpg), match(as.character(out$response.level), colnames(p$fit)))
  fit <- p$fit[idx]
  se_logit <- p$se.fit[idx] / (fit * (1 - fit))
  tcrit <- stats::qt(0.975, df = ggeffects:::.get_df(m))
  expect_equal(out$predicted, fit, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$conf.low, stats::plogis(stats::qlogis(fit) - tcrit * se_logit), tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$conf.high, stats::plogis(stats::qlogis(fit) + tcrit * se_logit), tolerance = 1e-6, ignore_attr = TRUE)
})


test_that("ggpredict mblogit with random effects, population level, #667", {
  skip_on_cran()
  set.seed(667)
  d <- data.frame(g = factor(rep(1:20, each = 30)), x = rnorm(600))
  u <- rnorm(20, 0, 0.7)[d$g]
  p <- cbind(1, exp(0.3 + 0.8 * d$x + u), exp(-0.2 - 0.5 * d$x + 0.5 * u))
  d$y <- factor(apply(p / rowSums(p), 1, function(pr) sample(c("a", "b", "c"), 1, prob = pr)))
  m <- suppressWarnings(mclogit::mblogit(y ~ x, data = d, random = ~ 1 | g, trace = FALSE))
  nd <- data.frame(x = c(-1, 0, 1), g = d$g[1])

  # population level: random effects set to zero
  out <- suppressMessages(predict_response(m, "x [-1, 0, 1]"))
  ref <- predict(m, newdata = nd, type = "response", conditional = FALSE)
  idx <- cbind(match(out$x, nd$x), match(as.character(out$response.level), colnames(ref)))
  expect_equal(out$predicted, ref[idx], tolerance = 1e-6, ignore_attr = TRUE)
  expect_true(all(out$conf.low < out$predicted & out$predicted < out$conf.high))

  # conditional predictions for the reference level of the group
  out <- suppressMessages(predict_response(m, "x [-1, 0, 1]", type = "random"))
  ref <- predict(m, newdata = nd, type = "response", conditional = TRUE)
  expect_equal(out$predicted, ref[idx], tolerance = 1e-6, ignore_attr = TRUE)
})


test_that("ggpredict returns mblogit point predictions without confidence intervals", {
  model <- mclogit::mblogit(
    Species ~ Sepal.Width,
    data = iris,
    control = mclogit::mclogit.control(trace = FALSE)
  )
  newdata <- data.frame(Sepal.Width = c(2.5, 3.5))
  expected <- stats::predict(model, newdata = newdata, type = "response")

  result <- ggpredict(model, "Sepal.Width [2.5, 3.5]", ci_level = NA)
  expect_identical(result$predicted, as.vector(t(expected)))
  expect_true(all(is.na(result$conf.low)))
  expect_true(all(is.na(result$conf.high)))
})
