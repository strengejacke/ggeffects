skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("emmeans")

test_that("ggpredict-log-/srqtresponse", {
  reprex <- data.frame(
    time = as.factor(c(1, 2, 3, 4, 5, 1, 2, 3, 4, 5, 1, 2, 3, 4, 5, 1, 2, 3, 4, 5, 1, 2, 3, 4, 5, 1, 2, 3, 4, 5)),
    group2 = c(1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2),
    id = c(10, 10, 10, 10, 10, 15, 15, 15, 15, 15, 20, 20, 20, 20, 20, 25, 25, 25, 25, 25, 30, 30, 30, 30, 30, 35, 35, 35, 35, 35), # nolint
    factor1 = as.factor(c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1)),
    factor2 = as.factor(c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1)),
    score = c(7, 7, 7, 4, 2, 2, 2, 2, 1, 1, 5, 5, 7, 8, 6, 0, 2, 3, 3, 3, 6, 8, 8, 8, 8, 2, 4, 4, 3, 2)
  )
  m1 <-  lm(sqrt(score + 5) ~ as.numeric(time) * group2, data = reprex)
  m2 <-  lm(log(score + 1) ~ as.numeric(time) * group2, data = reprex)

  # log-response
  p1 <- ggpredict(m1, c("time", "group2"), verbose = FALSE)
  p2 <- as.data.frame(emmeans::emmeans(m1, c("time", "group2"), at = list(time = 1:5), type = "response"))
  p3 <- ggaverage(m1, c("time", "group2"), verbose = FALSE)
  p4 <- predict_response(m1, c("time", "group2"), margin = "average", verbose = FALSE)
  expect_equal(p1$predicted[1], p2$response[1], tolerance = 1e-3)
  expect_equal(p1$predicted[1], 6.677575, tolerance = 1e-3)
  expect_equal(p1$predicted[1], p3$predicted[1], tolerance = 1e-3)
  expect_equal(p1$predicted[1], p4$predicted[1], tolerance = 1e-3)
  expect_equal(p1$conf.low, p3$conf.low, tolerance = 1e-3)
  expect_equal(p1$conf.low, p4$conf.low, tolerance = 1e-3)

  # sqrt-response
  p1 <- ggpredict(m2, c("time", "group2"), verbose = FALSE)
  p2 <- as.data.frame(emmeans::emmeans(m2, c("time", "group2"), at = list(time = 1:5), type = "response"))
  p3 <- ggaverage(m2, c("time", "group2"), verbose = FALSE)
  p4 <- predict_response(m2, c("time", "group2"), margin = "average", verbose = FALSE)
  expect_equal(p1$predicted[1], p2$response[1], tolerance = 1e-3)
  expect_equal(p1$predicted[1], 6.743365, tolerance = 1e-3)
  expect_equal(p1$predicted[1], p3$predicted[1], tolerance = 1e-3)
  expect_equal(p1$predicted[1], p4$predicted[1], tolerance = 1e-3)
  expect_equal(p1$conf.low, p3$conf.low, tolerance = 1e-3)
  expect_equal(p1$conf.low, p4$conf.low, tolerance = 1e-3)
})

test_that("ggpredict-sqrt-response", {
  data(mtcars)
  m1 <- lm(log(mpg) ~ factor(cyl), mtcars)
  m2 <- lm(log10(mpg) ~ factor(cyl), mtcars)
  expect_message({
    out1 <- ggemmeans(m1, "cyl")
  })
  expect_message({
    out2 <- ggemmeans(m2, "cyl")
  })
  expect_equal(out1$predicted[1], out2$predicted[1], tolerance = 1e-3)
})

skip_if_not_installed("withr")
skip_if_not_installed("vdiffr")

withr::with_environment(
  new.env(),
  test_that("ggpredict-backtransformed raw data", {
    skip_if_not_installed("lme4")
    skip_if_not_installed("ggplot2")
    data(sleepstudy, package = "lme4")
    model <- lme4::lmer(log(Reaction) ~ Days + (1 | Subject), data = sleepstudy)

    expect_message(
      {
        pr <- ggpredict(model, "Days", back_transform = FALSE)
      },
      regex = "Model has log transformed response"
    )
    d <- attr(pr, "rawdata")
    expect_equal(
      d$response[1:10],
      c(
        5.5197, 5.55569, 5.52466, 5.77281, 5.87732, 6.02753, 5.94595,
        5.67039, 6.06515, 6.14494
      ),
      tolerance = 1e-4
    )
    set.seed(123)
    vdiffr::expect_doppelganger(
      "show_data, back-transformed-FALSE",
      suppressWarnings(plot(pr, show_data = TRUE, verbose = FALSE))
    )

    pr <- ggpredict(model, "Days", back_transform = TRUE, verbose = FALSE)
    d <- attr(pr, "rawdata")
    expect_equal(
      d$response[1:10],
      c(
        249.56, 258.7047, 250.8006, 321.4398, 356.8519, 414.6901, 382.2038,
        290.1486, 430.5853, 466.3535
      ),
      tolerance = 1e-4
    )
    set.seed(123)
    vdiffr::expect_doppelganger(
      "show_data, back-transformed-TRUE",
      suppressWarnings(plot(pr, show_data = TRUE, verbose = FALSE))
    )
  })
)


test_that("log(y + c) and sqrt(y + c) responses are back-transformed without alert about unknown functions", {
  skip_if_not_installed("lme4")
  set.seed(1)
  d <- data.frame(x = runif(100, 0, 5), g = factor(rep(1:10, 10)))
  d$y <- rpois(100, exp(0.3 + 0.3 * d$x)) + 1
  newdata <- data.frame(x = c(0, 2, 4))
  models <- list(
    lm_log = lm(log(y + 0.5) ~ x, data = d),
    lmer_log = suppressMessages(lme4::lmer(log(y + 0.5) ~ x + (1 | g), data = d)),
    lm_sqrt = lm(sqrt(y + 0.5) ~ x, data = d)
  )
  for (name in names(models)) {
    m <- models[[name]]
    expect_message(predict_response(m, "x [0, 2, 4]"), regex = "Back-transforming", info = name)
    out <- suppressMessages(predict_response(m, "x [0, 2, 4]"))
    expect_no_match(
      testthat::capture_messages(predict_response(m, "x [0, 2, 4]")),
      "could not be determined"
    )
    if (inherits(m, "merMod")) {
      link_scale <- predict(m, newdata, re.form = NA)
    } else {
      link_scale <- predict(m, newdata)
    }
    expected <- if (startsWith(name, "lm_sqrt")) link_scale^2 - 0.5 else exp(link_scale) - 0.5
    expect_equal(out$predicted, unname(expected), tolerance = 1e-6, info = name)
  }
})

test_that("raw data match the transformed scale for log(y + c) and sqrt(y + c) without back-transformation", {
  set.seed(1)
  d <- data.frame(x = runif(100, 0, 5))
  d$y <- rpois(100, exp(0.3 + 0.3 * d$x)) + 1
  m1 <- lm(log(y + 0.5) ~ x, data = d)
  m2 <- lm(sqrt(y + 0.5) ~ x, data = d)
  m3 <- lm(log(y + 1) ~ x, data = d)
  r1 <- attr(predict_response(m1, "x [0, 2, 4]", back_transform = FALSE, verbose = FALSE), "rawdata")
  r2 <- attr(predict_response(m2, "x [0, 2, 4]", back_transform = FALSE, verbose = FALSE), "rawdata")
  r3 <- attr(predict_response(m3, "x [0, 2, 4]", back_transform = FALSE, verbose = FALSE), "rawdata")
  expect_equal(sort(r1$response), sort(log(d$y + 0.5)), tolerance = 1e-6)
  expect_equal(sort(r2$response), sort(sqrt(d$y + 0.5)), tolerance = 1e-6)
  expect_equal(sort(r3$response), sort(log(d$y + 1)), tolerance = 1e-6)
})


test_that("raw data are found for log(c + y) responses", {
  set.seed(1)
  d <- data.frame(x = runif(100, 0, 5))
  d$y <- rpois(100, exp(0.3 + 0.3 * d$x)) + 1
  m <- lm(log(0.5 + y) ~ x, data = d)
  r1 <- attr(predict_response(m, "x [0, 2, 4]", verbose = FALSE), "rawdata")
  r2 <- attr(predict_response(m, "x [0, 2, 4]", back_transform = FALSE, verbose = FALSE), "rawdata")
  expect_equal(sort(r1$response), sort(d$y), tolerance = 1e-6)
  expect_equal(sort(r2$response), sort(log(d$y + 0.5)), tolerance = 1e-6)
})


test_that("no raw data for responses where the model frame lacks the response and no constant is known", {
  set.seed(1)
  d <- data.frame(x = runif(100, 0, 5))
  d$y <- rpois(100, exp(0.3 + 0.3 * d$x)) + 1
  models <- list(
    log_div = lm(log(y / 100) ~ x, data = d),
    exp_div = lm(exp(y / 100) ~ x, data = d),
    log_mult = lm(log(y * 2) ~ x, data = d),
    rank = lm(rank(y) ~ x, data = d)
  )
  for (name in names(models)) {
    out <- suppressMessages(predict_response(models[[name]], "x [0, 2, 4]", verbose = FALSE))
    expect_null(attr(out, "rawdata"), info = name)
  }
})


test_that("responses with a data-dependent constant give an alert and stay on the transformed scale", {
  set.seed(1)
  d <- data.frame(x = runif(100, 0, 5))
  d$y <- rnorm(100, 1 + 0.3 * d$x)
  m1 <- lm(log(y + abs(min(y)) + 0.01) ~ x, data = d)
  m2 <- lm(sqrt(y + abs(min(y))) ~ x, data = d)
  nd <- data.frame(x = c(0, 2, 4))
  expect_message(
    predict_response(m1, "x [0, 2, 4]"),
    regexp = "could\\s+not\\s+be\\s+determined"
  )
  expect_message(
    predict_response(m2, "x [0, 2, 4]"),
    regexp = "Predictions are on the transformed scale"
  )
  out1 <- suppressMessages(predict_response(m1, "x [0, 2, 4]"))
  out2 <- suppressMessages(predict_response(m2, "x [0, 2, 4]"))
  expect_equal(out1$predicted, unname(predict(m1, newdata = nd)), tolerance = 1e-6)
  expect_equal(out2$predicted, unname(predict(m2, newdata = nd)), tolerance = 1e-6)
  expect_silent(predict_response(m1, "x [0, 2, 4]", verbose = FALSE))
  # axis and plot titles show the transformation, not the response name
  expect_identical(attr(out1, "y.title"), "log(y + abs(min(y)) + 0.01)")
  expect_identical(attr(out1, "title"), "Predicted values of log(y + abs(min(y)) + 0.01)")
  expect_identical(attr(out2, "y.title"), "sqrt(y + abs(min(y)))")
  expect_null(attr(out1, "transformed_response"))
  # subtraction in the response is kept in the title
  m5 <- lm(log(y - min(y) + 1) ~ x, data = d)
  out5 <- suppressMessages(predict_response(m5, "x [0, 2, 4]"))
  expect_identical(attr(out5, "y.title"), "log(y - min(y) + 1)")
  expect_match(
    capture_messages(predict_response(m5, "x [0, 2, 4]")),
    "log(y - min(y) + 1)",
    fixed = TRUE
  )
  # known constants keep the response name
  m4 <- lm(log(y + 5.5) ~ x, data = d)
  out4 <- suppressMessages(predict_response(m4, "x [0, 2, 4]"))
  expect_identical(attr(out4, "y.title"), "y")
  # known constants do not give this alert
  d$y2 <- d$y + 5
  m3 <- lm(log(y2 + 0.5) ~ x, data = d)
  expect_no_match(
    capture_messages(predict_response(m3, "x [0, 2, 4]")),
    "could\\s+not\\s+be\\s+determined"
  )
})
