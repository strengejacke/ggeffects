skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("pscl")
skip_if_not_installed("glmmTMB")

data(Salamanders, package = "glmmTMB")

m1 <- pscl::zeroinfl(
  count ~ mined | mined,
  dist = "poisson",
  data = Salamanders
)
m2 <- pscl::hurdle(
  count ~ mined | mined,
  dist = "poisson",
  zero.dist = "poisson",
  data = Salamanders
)
m3 <- pscl::hurdle(
  count ~ mined | mined,
  dist = "poisson",
  zero.dist = "binomial",
  data = Salamanders
)
m4 <- pscl::hurdle(
  count ~ mined | mined,
  dist = "poisson",
  zero.dist = "binomial",
  link = "log",
  data = Salamanders
)
m5 <- suppressWarnings(pscl::zeroinfl(
  count ~ mined | mined,
  dist = "negbin",
  link = "log",
  data = Salamanders
))

test_that("ggpredict, pscl", {
  expect_s3_class(ggpredict(m1, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggpredict(m1, "mined", type = "zero_inflated"), "data.frame")
  expect_s3_class(ggpredict(m2, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggpredict(m2, "mined", type = "zero_inflated"), "data.frame")
  expect_s3_class(ggpredict(m3, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggpredict(m3, "mined", type = "zero_inflated"), "data.frame")
  expect_s3_class(ggpredict(m4, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggpredict(m4, "mined", type = "zero_inflated"), "data.frame")
  expect_s3_class(ggpredict(m5, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggpredict(m5, "mined", type = "zero_inflated"), "data.frame")
})

test_that("ggpredict, pscl", {
  skip_on_cran()
  set.seed(123)
  pr <- ggpredict(m1, "mined", type = "zero_inflated")
  expect_equal(pr$conf.low, c(0.17311, 2.01717), tolerance = 1e-3)

  model <- pscl::zeroinfl(
    count ~ mined * spp | mined * spp,
    dist = "poisson",
    data = Salamanders
  )
  set.seed(123)
  pr <- ggpredict(model, c("mined", "spp"), type = "zero_inflated")
  expect_equal(
    pr$conf.low,
    c(
      1e-05,
      1e-05,
      0.03704,
      1e-05,
      1e-05,
      0.14815,
      0.13418,
      1.61886,
      0.04808,
      1.81329,
      0.48571,
      3.07056,
      3.1093,
      1.33136
    ),
    tolerance = 1e-2
  )
})

test_that("ggemmeans, pscl", {
  skip_if_not_installed("emmeans")
  expect_s3_class(ggemmeans(m1, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggemmeans(m1, "mined", type = "zero_inflated"), "data.frame")
  expect_s3_class(ggemmeans(m2, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggemmeans(m2, "mined", type = "zero_inflated"), "data.frame")
  expect_s3_class(ggemmeans(m3, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggemmeans(m3, "mined", type = "zero_inflated"), "data.frame")
  expect_s3_class(ggemmeans(m4, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggemmeans(m4, "mined", type = "zero_inflated"), "data.frame")
  expect_s3_class(ggemmeans(m5, "mined", type = "fixed"), "data.frame")
  expect_s3_class(ggemmeans(m5, "mined", type = "zero_inflated"), "data.frame")
})

test_that("compare, pscl", {
  skip_if_not_installed("emmeans")
  p1 <- ggemmeans(m1, "mined", type = "fixed")
  p2 <- ggpredict(m1, "mined", type = "fixed")
  expect_equal(p1$predicted[1], p2$predicted[1], tolerance = 1e-3)

  p1 <- ggemmeans(m1, "mined", type = "zero_inflated")
  p2 <- ggpredict(m1, "mined", type = "zero_inflated")
  expect_equal(p1$predicted[1], p2$predicted[1], tolerance = 1e-3)

  p1 <- ggemmeans(m2, "mined", type = "fixed")
  p2 <- ggpredict(m2, "mined", type = "fixed")
  expect_equal(p1$predicted[1], p2$predicted[1], tolerance = 1e-3)

  p1 <- ggemmeans(m2, "mined", type = "zero_inflated")
  p2 <- ggpredict(m2, "mined", type = "zero_inflated")
  expect_equal(p1$predicted[1], p2$predicted[1], tolerance = 1e-3)

  p1 <- ggemmeans(m5, "mined", type = "fixed")
  p2 <- ggpredict(m5, "mined", type = "fixed")
  expect_equal(p1$predicted[1], p2$predicted[1], tolerance = 1e-3)

  p1 <- ggemmeans(m5, "mined", type = "zero_inflated")
  p2 <- ggpredict(m5, "mined", type = "zero_inflated")
  expect_equal(p1$predicted[1], p2$predicted[1], tolerance = 1e-3)
})

test_that("pscl, offset, interaction and CI", {
  # Generate some data
  set.seed(123)
  N <- 100 # Samples
  x <- runif(N, 0, 5) # Predictor 1
  z <- runif(N, 0, 5) # Predictor 2
  off <- rgamma(N, 3, 2) # Offset variable
  yhat <- -1 + x * 0.2 + z * -0.2 + z * x * 0.2 + log(off) # Prediction on log scale
  dat <- data.frame(y = NA, x, z, logOff = log(off)) # Storage dataframe

  dat$y <- rpois(N, exp(yhat)) # Poisson process
  dat$y <- ifelse(rbinom(N, 1, 0.3), 0, dat$y) # Zero-inflation process

  # Fit zeroinfl and glm model
  # Interaction b/w x and z
  model <- pscl::zeroinfl(
    y ~ offset(logOff) + x * z | 1,
    data = dat,
    dist = "poisson"
  )

  pr <- ggpredict(model, c("x", "z"))
  expect_equal(
    pr$conf.low,
    c(
      0.10175,
      0.10842,
      0.07738,
      0.15311,
      0.17543,
      0.14137,
      0.2299,
      0.28352,
      0.25811,
      0.34404,
      0.45742,
      0.47084,
      0.51189,
      0.73575,
      0.85762,
      0.75364,
      1.17695,
      1.55786,
      1.08708,
      1.86238,
      2.81383,
      1.51007,
      2.8848,
      5.01418,
      1.9918,
      4.32397,
      8.65455,
      2.51388,
      6.28353,
      14.25571,
      3.09229,
      8.96366,
      22.76232
    ),
    tolerance = 1e-3
  )
})


test_that("pscl, validate all functions against predict", {
  skip_if_not_installed("marginaleffects")
  data(Salamanders, package = "glmmTMB")
  m <- pscl::hurdle(count ~ spp | spp, data = Salamanders)
  nd <- new_data(m, "spp")

  out1 <- predict(m, newdata = nd, type = "count")
  out2 <- ggpredict(m, "spp", type = "fixed")
  out3 <- ggaverage(m, "spp", type = "count")
  out4 <- marginaleffects::avg_predictions(m, variables = "spp", type = "count")

  expect_equal(out1, out2$predicted, tolerance = 1e-3, ignore_attr = TRUE)
  expect_equal(out1, out3$predicted, tolerance = 1e-3, ignore_attr = TRUE)
  expect_equal(out1, out4$estimate, tolerance = 1e-3, ignore_attr = TRUE)

  out1 <- predict(m, newdata = nd, type = "response")
  out2 <- ggpredict(m, "spp", type = "zero_inflated")
  out3 <- ggaverage(m, "spp", type = "zero_inflated")
  out4 <- marginaleffects::avg_predictions(m, variables = "spp")

  expect_equal(out1, out2$predicted, tolerance = 1e-3, ignore_attr = TRUE)
  expect_equal(out1, out3$predicted, tolerance = 1e-3, ignore_attr = TRUE)
  expect_equal(out1, out4$estimate, tolerance = 1e-3, ignore_attr = TRUE)
})

test_that("pscl, zero-inflated CIs for ordered factors match those of unordered factors", {
  set.seed(123)
  d <- data.frame(g = sample(c("lo", "mid", "hi"), 400, replace = TRUE), x = rnorm(400))
  d$f <- factor(d$g, levels = c("lo", "mid", "hi"))
  d$o <- factor(d$g, levels = c("lo", "mid", "hi"), ordered = TRUE)
  d$y <- rpois(400, exp(0.3 + 0.3 * d$x + 0.4 * as.integer(d$f))) * rbinom(400, 1, 0.7)
  m_f <- pscl::zeroinfl(y ~ x + f | f, data = d)
  m_o <- pscl::zeroinfl(y ~ x + o | o, data = d)
  set.seed(1)
  out_f <- predict_response(m_f, "f", type = "zero_inflated", nsim = 5000)
  set.seed(1)
  out_o <- predict_response(m_o, "o", type = "zero_inflated", nsim = 5000)
  expect_equal(out_o$predicted, out_f$predicted, tolerance = 1e-3)
  expect_equal(out_o$conf.low, out_f$conf.low, tolerance = 0.02)
  expect_equal(out_o$conf.high, out_f$conf.high, tolerance = 0.02)
})

test_that("pscl, predictions without CI if simulation returns a warning", {
  data(Salamanders, package = "glmmTMB")
  m <- pscl::zeroinfl(count ~ mined | mined, dist = "poisson", data = Salamanders)
  local_mocked_bindings(.simulate_zi_predictions = function(...) simpleWarning("simulation failed"))
  expect_output(predict_response(m, "mined", type = "zero_inflated"), "could not be computed")
  junk <- capture.output({
    out <- predict_response(m, "mined", type = "zero_inflated")
  })
  expect_true(all(is.na(out$conf.low)))
  expect_false(anyNA(out$predicted))
})

test_that("ggpredict, zeroinfl and hurdle, character and factor predictors agree", {
  # character predictors are sorted by `model.matrix()`, the data grid keeps
  # the order of appearance ("yes" before "no")
  d <- Salamanders
  d$mined_chr <- as.character(d$mined)
  for (fun in list(pscl::zeroinfl, pscl::hurdle)) {
    m_fct <- fun(count ~ mined | mined, dist = "poisson", data = d)
    m_chr <- fun(count ~ mined_chr | mined_chr, dist = "poisson", data = d)
    for (type in c("fixed", "zi_prob", "zero_inflated")) {
      set.seed(1)
      out_fct <- as.data.frame(suppressMessages(
        ggpredict(m_fct, "mined", type = type, verbose = FALSE)
      ))
      set.seed(1)
      out_chr <- as.data.frame(suppressMessages(
        ggpredict(m_chr, "mined_chr", type = type, verbose = FALSE)
      ))
      out_fct <- out_fct[order(as.character(out_fct$x)), ]
      out_chr <- out_chr[order(as.character(out_chr$x)), ]
      tol <- if (type == "zero_inflated") 0.1 else 1e-3
      expect_false(anyNA(out_chr$conf.low))
      expect_equal(out_chr$predicted, out_fct$predicted, tolerance = 1e-3)
      expect_equal(out_chr$conf.low, out_fct$conf.low, tolerance = tol)
      expect_equal(out_chr$conf.high, out_fct$conf.high, tolerance = tol)
    }
  }
})

test_that("ggpredict, zeroinfl, standard errors with character predictor held constant", {
  # "narrow" is the most common value and the reference level
  d <- Salamanders
  d$mined_chr <- as.character(d$mined)
  d$cover_chr <- ifelse(d$cover > 1, "wide", "narrow")
  m <- pscl::zeroinfl(count ~ mined_chr + cover_chr | mined_chr, dist = "poisson", data = d)
  out <- suppressMessages(ggpredict(m, "mined_chr", verbose = FALSE))
  newdata <- data.frame(
    mined_chr = factor(as.character(out$x), levels = c("no", "yes")),
    cover_chr = factor("narrow", levels = c("narrow", "wide"))
  )
  X <- stats::model.matrix(~ mined_chr + cover_chr, newdata)
  count_coef <- startsWith(rownames(stats::vcov(m)), "count_")
  V <- stats::vcov(m)[count_coef, count_coef]
  expect_equal(out$std.error, sqrt(rowSums((X %*% V) * X)), tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("pscl, standard errors use the basis of poly(), ns() and scale() from the model data", {
  set.seed(123)
  d <- data.frame(x = rnorm(300), z = rnorm(300), exposure = runif(300, 1, 4))
  d$count <- rpois(300, exp(0.5 + 0.3 * d$x)) * rbinom(300, 1, 0.8)
  for (term in c("poly(x, 2)", "splines::ns(x, 3)", "scale(x)", "poly(x, 2) + offset(log(exposure))")) {
    f <- stats::as.formula(paste("count ~ z +", term, "| 1"))
    for (fit in list(pscl::zeroinfl, pscl::hurdle)) {
      model <- fit(f, data = d)
      out <- ggpredict(model, "x [0,1]", verbose = FALSE)
      mf <- stats::model.frame(
        stats::delete.response(model$terms$full),
        data.frame(x = 0:1, z = mean(d$z), exposure = 1)
      )
      X <- stats::model.matrix(stats::delete.response(model$terms$count), mf)
      count_model <- startsWith(colnames(vcov(model)), "count_")
      V <- vcov(model)[count_model, count_model]
      expect_equal(out$std.error, sqrt(rowSums((X %*% V) * X)), tolerance = 1e-6, ignore_attr = TRUE)
    }
  }
})
