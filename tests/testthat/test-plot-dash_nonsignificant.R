skip_if_not_installed("ggplot2")

# interaction with one significant and one non-significant slope
set.seed(1)
d <- data.frame(g = factor(rep(c("a", "b"), each = 100)), x = rnorm(200))
d$y <- ifelse(d$g == "a", 0.8 * d$x, 0) + rnorm(200)
m <- lm(y ~ x * g, data = d)

line_data <- function(p) {
  ld <- ggplot2::layer_data(p, 1)
  ld[order(ld$group), ]
}

test_that("dash_nonsignificant sets linetype per group", {
  pr <- predict_response(m, c("x", "g"))
  ld <- line_data(plot(pr, dash_nonsignificant = TRUE))
  expect_identical(unique(as.character(ld$linetype[ld$group == 1])), "solid")
  expect_identical(unique(as.character(ld$linetype[ld$group == 2])), "dashed")
})

test_that("default output is unchanged", {
  pr <- predict_response(m, c("x", "g"))
  a <- ggplot2::layer_data(plot(pr), 1)
  b <- ggplot2::layer_data(plot(pr, dash_nonsignificant = FALSE), 1)
  expect_identical(a, b)
  expect_true(all(a$linetype == 1))
})

test_that("single term without groups", {
  m1 <- lm(y ~ x, data = d)
  pr <- predict_response(m1, "x")
  ld <- ggplot2::layer_data(plot(pr, dash_nonsignificant = TRUE), 1)
  expect_identical(unique(as.character(ld$linetype)), "solid")
})

test_that("message if slopes are not available", {
  pr <- predict_response(m, c("g", "x"))
  expect_message(plot(pr, dash_nonsignificant = TRUE), regex = "first focal term")
  p <- suppressMessages(plot(pr, dash_nonsignificant = TRUE))
  expect_identical(
    ggplot2::layer_data(p, 1),
    ggplot2::layer_data(plot(pr), 1)
  )
  # model object cannot be retrieved
  pr <- predict_response(m, c("x", "g"))
  attr(pr, "model.name") <- "no_such_model_xyz"
  expect_message(
    plot(pr, dash_nonsignificant = TRUE),
    regex = "model"
  )
})

test_that("slopes use the condition of the predictions", {
  set.seed(2)
  d2 <- data.frame(
    g = factor(rep(c("a", "b"), each = 150)),
    x = rnorm(300),
    z = rnorm(300)
  )
  d2$y <- ifelse(d2$g == "a", 0.5, 0) * d2$x + 0.8 * d2$x * d2$z + rnorm(300)
  m2 <- lm(y ~ x * g + x * z, data = d2)
  # slope in group b is about 0 at mean(z), but about 1.6 at z = 2
  pr <- predict_response(m2, c("x", "g"))
  ld <- line_data(plot(pr, dash_nonsignificant = TRUE))
  expect_identical(unique(as.character(ld$linetype[ld$group == 2])), "dashed")
  pr <- predict_response(m2, c("x", "g"), condition = c(z = 2))
  ld <- line_data(plot(pr, dash_nonsignificant = TRUE))
  expect_identical(unique(as.character(ld$linetype[ld$group == 2])), "solid")
})

test_that("nonlinear first focal term gives a message", {
  set.seed(3)
  d3 <- data.frame(g = factor(rep(c("a", "b"), each = 100)), x = runif(200, -1, 1))
  d3$y <- ifelse(d3$g == "a", 0, 3 * d3$x^2) + rnorm(200, sd = 0.3)
  for (f in c("y ~ poly(x, 2) * g", "y ~ x * g + I(x^2) * g", "y ~ splines::ns(x, 3) * g")) {
    m3 <- lm(as.formula(f), data = d3)
    pr <- predict_response(m3, c("x", "g"))
    expect_message(plot(pr, dash_nonsignificant = TRUE), regex = "polynomial")
    expect_identical(
      ggplot2::layer_data(suppressMessages(plot(pr, dash_nonsignificant = TRUE)), 1),
      ggplot2::layer_data(plot(pr), 1)
    )
  }
  # nonlinear non-focal covariate is fine
  d3$w <- rnorm(200)
  m3 <- lm(y ~ x * g + poly(w, 2), data = d3)
  pr <- predict_response(m3, c("x", "g"))
  expect_silent(plot(pr, dash_nonsignificant = TRUE))
})

test_that("colors = 'bw' ignores the argument", {
  pr <- predict_response(m, c("x", "g"))
  expect_message(plot(pr, dash_nonsignificant = TRUE, colors = "bw"), regex = "Black-and-white")
  expect_identical(
    ggplot2::layer_data(suppressMessages(plot(pr, dash_nonsignificant = TRUE, colors = "bw")), 1),
    ggplot2::layer_data(plot(pr, colors = "bw"), 1)
  )
})

test_that("message for continuous grouping, third term, character group", {
  d$z <- rnorm(200)
  d$h <- factor(rep(c("u", "v"), 100))
  pr <- predict_response(lm(y ~ x * z, data = d), c("x", "z"))
  expect_message(plot(pr, dash_nonsignificant = TRUE), regex = "factor")
  pr <- predict_response(lm(y ~ x * g * h, data = d), c("x", "g", "h"))
  expect_message(plot(pr, dash_nonsignificant = TRUE), regex = "one grouping term|Only one")
  d$gc <- as.character(d$g)
  pr <- predict_response(lm(y ~ x * gc, data = d), c("x", "gc"))
  expect_message(plot(pr, dash_nonsignificant = TRUE), regex = "factor")
})

test_that("non-estimable slope is drawn dashed", {
  d4 <- data.frame(
    g = factor(rep(c("a", "b", "c"), each = 50)),
    x = c(rnorm(100), rep(1, 50))
  )
  d4$y <- ifelse(d4$g == "a", d4$x, 0) + rnorm(150)
  m4 <- suppressWarnings(lm(y ~ x * g, data = d4))
  pr <- suppressWarnings(predict_response(m4, c("x", "g")))
  ld <- suppressWarnings(line_data(plot(pr, dash_nonsignificant = TRUE)))
  expect_false(anyNA(ld$linetype))
})

test_that("slopes use the factor levels of the drawn lines", {
  set.seed(5)
  d5 <- data.frame(g = factor(rep(c("a", "b"), each = 150)), x = rnorm(300), h = factor(sample(c("u", "v"), 300, TRUE)))
  d5$y <- ifelse(d5$h == "u", 0, 0.9) * d5$x + ifelse(d5$g == "a", 0.5, 0) * d5$x + rnorm(300)
  m5 <- lm(y ~ x * g + x * h, data = d5)
  ld <- line_data(plot(predict_response(m5, c("x", "g")), dash_nonsignificant = TRUE))
  expect_identical(unique(as.character(ld$linetype[ld$group == 2])), "dashed")
  ld <- line_data(plot(predict_response(m5, c("x", "g"), margin = "marginalmeans"), dash_nonsignificant = TRUE))
  expect_identical(unique(as.character(ld$linetype[ld$group == 2])), "solid")
})
