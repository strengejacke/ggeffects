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


test_that("ggpredict, mclogit and mblogit, vcov", {
  data(Transport, package = "mclogit")
  set.seed(1)
  d <- data.frame(x = rnorm(400), g = gl(20, 20))
  d$y <- factor(sample(c("a", "b", "c"), 400, replace = TRUE))
  models <- list(
    mclogit::mclogit(cbind(resp, suburb) ~ distance + cost, data = Transport, trace = FALSE),
    mclogit::mblogit(y ~ x, data = d, trace = FALSE),
    suppressWarnings(mclogit::mblogit(y ~ x, data = d, random = ~ 1 | g, trace = FALSE))
  )
  for (m in models) {
    terms <- if (inherits(m, "mblogit")) "x [0,1]" else "cost"
    out1 <- suppressMessages(ggpredict(m, terms))
    out2 <- suppressMessages(ggpredict(m, terms, vcov = vcov(m)))
    out3 <- suppressMessages(ggpredict(m, terms, vcov = 4 * vcov(m)))
    expect_equal(out2$conf.low, out1$conf.low, tolerance = 1e-5)
    expect_equal(out2$conf.high, out1$conf.high, tolerance = 1e-5)
    expect_equal(
      qlogis(out3$conf.high) - qlogis(out3$conf.low),
      2 * (qlogis(out1$conf.high) - qlogis(out1$conf.low)),
      tolerance = 1e-5
    )
  }

  # function with arguments
  scaled_vcov <- function(x, scale = 1, ...) scale * stats::vcov(x)
  out4 <- suppressMessages(ggpredict(m, terms, vcov = scaled_vcov, vcov_args = list(scale = 4)))
  expect_equal(out4$conf.low, out3$conf.low, tolerance = 1e-5)
  # random effects
  expect_message(ggpredict(m, terms, type = "random", vcov = vcov(m)), regex = "ignored")
  # predictions of models fitted with "MQL" do not include random effects
  m <- suppressWarnings(mclogit::mblogit(y ~ x, data = d, random = ~ 1 | g, method = "MQL", trace = FALSE))
  out1 <- ggpredict(m, terms, type = "random", verbose = FALSE)
  out2 <- ggpredict(m, terms, type = "random", vcov = 4 * vcov(m), verbose = FALSE)
  expect_equal(out2$std.error, 2 * out1$std.error, tolerance = 1e-5)

  # singular matrix, delta method
  m <- models[[2]]
  direction <- c(0.2, -0.1, 0.3, 0.1)
  out <- suppressMessages(ggpredict(m, "x [0,1]", vcov = 0.01 * tcrossprod(direction)))
  m2 <- m
  m2$coefmat <- m$coefmat + 1e-5 * matrix(direction, nrow(m$coefmat), byrow = FALSE)
  m2$coefficients <- m$coefficients + 1e-5 * direction
  newdata <- data.frame(x = 0:1)
  probabilities <- predict(m, newdata = newdata, type = "response")
  change <- (predict(m2, newdata = newdata, type = "response") - probabilities) / 1e-5
  se <- 0.1 * abs(change) / (probabilities * (1 - probabilities))
  expect_equal(out$std.error, as.vector(t(se)), tolerance = 1e-3)
})


test_that("ggpredict, mclogit and mblogit, factors that are held constant", {
  data(housing, package = "MASS")
  housing$type2 <- as.character(housing$Type)
  nd <- expand.grid(Infl = levels(housing$Infl), Type = levels(housing$Type))
  nd$type2 <- as.character(nd$Type)
  for (i in c("Type", "type2")) {
    m <- mclogit::mblogit(reformulate(c("Infl", i), "Sat"), data = housing, weights = Freq, trace = FALSE)
    out <- ggpredict(m, "Infl", condition = c(Type = "Atrium", type2 = "Atrium")[i])
    expected <- predict(m, newdata = nd, type = "response")[nd$Type == "Atrium", ]
    expect_equal(out$predicted, as.vector(t(expected)), tolerance = 1e-6)
    expect_false(anyNA(out$conf.low))
  }

  # focal values in different order, and ordered factor
  housing$ord <- factor(housing$Type, ordered = TRUE)
  nd$ord <- factor(nd$Type, levels = levels(housing$Type), ordered = TRUE)
  low <- nd[nd$Infl == "Low", ]
  models <- list(
    type2 = mclogit::mblogit(Sat ~ Infl + type2, data = housing, weights = Freq, trace = FALSE),
    ord = mclogit::mblogit(Sat ~ Infl + ord, data = housing, weights = Freq, trace = FALSE)
  )
  for (i in names(models)) {
    expected <- as.vector(t(predict(models[[i]], newdata = nd, type = "response")[nd$Infl == "Low", ]))
    focal <- paste0(i, " [Tower,Terrace,Atrium,Apartment]")
    out <- ggpredict(models[[i]], focal, condition = c(Infl = "Low"), verbose = FALSE)
    out <- out[order(match(out$x, low$Type)), ]
    expect_equal(out$predicted, expected, tolerance = 1e-6)
  }

  data(Transport, package = "mclogit")
  set.seed(1)
  Transport$f <- factor(sample(c("a", "b", "c"), nrow(Transport), replace = TRUE))
  m <- mclogit::mclogit(cbind(resp, suburb) ~ cost + f, data = Transport, trace = FALSE)
  expect_false(anyNA(ggpredict(m, "cost")$conf.low))

  # ordered factor
  Transport$ord <- factor(Transport$f, ordered = TRUE)
  m2 <- mclogit::mclogit(cbind(resp, suburb) ~ cost + ord, data = Transport, trace = FALSE)
  out1 <- ggpredict(m, "f", verbose = FALSE)
  out2 <- ggpredict(m2, "ord", verbose = FALSE)
  expect_equal(out2$predicted, out1$predicted, tolerance = 1e-4)
  expect_equal(out2$conf.low, out1$conf.low, tolerance = 1e-4)
})
