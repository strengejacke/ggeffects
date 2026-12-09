skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("marginaleffects")
skip_if_not_installed("emmeans")
skip_if_not_installed("datawizard")

test_that("test_predictions, engine emmeans", {
  data(efc, package = "ggeffects")
  efc$c172code <- as.factor(efc$c172code)
  efc$c161sex <- as.factor(efc$c161sex)
  efc$e15relat <- as.factor(efc$e15relat)
  efc$e42dep <- as.factor(efc$e42dep)
  levels(efc$c161sex) <- c("male", "female")

  # single focal term
  m <- lm(barthtot ~ c12hour + neg_c_7 + c161sex + c172code, data = efc)

  # categorical
  out <- test_predictions(m, "c172code")
  expect_equal(out$Contrast, c(-2.88466, -1.21664, 1.66802), tolerance = 1e-3)

  # multiple focal terms, interaction
  m <- lm(barthtot ~ c12hour + neg_c_7 + c161sex * c172code, data = efc)

  # difference-in-difference
  out <- test_predictions(m, c("c172code", "c161sex"), test = "interaction")
  expect_equal(out$Contrast, c(-1.28159, 3.02394, 4.30553), tolerance = 1e-3)
  expect_identical(out$c172code, c("1-2", "1-3", "2-3"))
  expect_identical(
    out$c161sex,
    c("male and female", "male and female", "male and female")
  )
  expect_identical(attributes(out)$test, "interaction")

  # interaction numeric * categorical
  m <- lm(barthtot ~ c12hour + neg_c_7 * c161sex, data = efc)
  out <- test_predictions(m, c("neg_c_7", "c161sex"), engine = "emmeans")
  expect_equal(out$Contrast, 0.34266, tolerance = 1e-3)
})


test_that("test_predictions, engine emmeans, glm binomial", {
  set.seed(123)
  dat <- data.frame(
    outcome = rbinom(n = 100, size = 1, prob = 0.35),
    var_binom = as.factor(rbinom(n = 100, size = 1, prob = 0.2)),
    var_cont = rnorm(n = 100, mean = 10, sd = 7),
    groups = sample(letters[1:4], size = 100, replace = TRUE)
  )

  # single focal term
  m <- glm(
    outcome ~ var_binom + var_cont + groups,
    data = dat,
    family = binomial()
  )

  # categorical
  out <- test_predictions(m, "var_binom", engine = "emmeans")
  expect_equal(out$Contrast, -0.02321, tolerance = 1e-3)
})


test_that("test_predictions, engine emmeans, 3-way interaction", {
  set.seed(12)
  dat <- data.frame(
    outcome = rnorm(n = 100),
    x1 = as.factor(rbinom(n = 100, size = 1, prob = 0.2)),
    x2 = as.factor(sample.int(3, 100, TRUE)),
    x3 = sample(letters[1:4], size = 100, replace = TRUE)
  )

  m <- lm(outcome ~ x1 * x2 * x3, data = dat)
  expect_snapshot(print(test_predictions(
    m,
    terms = c("x1", "x2", "x3"),
    engine = "emmeans"
  )))
  expect_snapshot(print(test_predictions(
    m,
    terms = c("x1", "x2", "x3"),
    engine = "emmeans",
    test = "interaction"
  )))
})


test_that("test_predictions, engine emmeans, by and variable name = level value", {
  data(coffee_data, package = "ggeffects")
  m <- lm(alertness ~ time * coffee + sex, data = coffee_data)

  out1 <- test_predictions(m, c("time", "coffee"), engine = "emmeans")
  emm <- emmeans::emmeans(m, specs = c("time", "coffee"))
  out2 <- as.data.frame(emmeans::contrast(emm, method = "pairwise"))
  expect_equal(
    out1$Contrast[1:3],
    out2$estimate[c(12, 10, 11)],
    tolerance = 1e-3
  )
  expect_identical(
    unlist(Map(
      function(i, j) paste(i[1], j[1], "-", i[2], j[2]),
      strsplit(out1$time, "-", fixed = TRUE),
      strsplit(out1$coffee, "-", fixed = TRUE)
    ))[1:3],
    out2$contrast[c(12, 10, 11)]
  )

  out1 <- test_predictions(
    m,
    c("time", "coffee"),
    by = "sex",
    engine = "emmeans"
  )
  emm <- emmeans::emmeans(m, specs = c("time", "coffee"), by = "sex")
  out2 <- as.data.frame(emmeans::contrast(emm, method = "pairwise"))
  expect_equal(
    out1$Contrast[1:3],
    out2$estimate[c(12, 10, 11)],
    tolerance = 1e-3
  )
  expect_identical(
    unlist(Map(
      function(i, j) paste(i[1], j[1], "-", i[2], j[2]),
      strsplit(out1$time, "-", fixed = TRUE),
      strsplit(out1$coffee, "-", fixed = TRUE)
    ))[1:3],
    as.character(out2$contrast)[c(12, 10, 11)]
  )

  expect_snapshot(print(test_predictions(
    m,
    c("time", "coffee"),
    engine = "emmeans"
  )))
  expect_snapshot(print(test_predictions(
    m,
    c("time", "coffee"),
    by = "sex",
    engine = "emmeans"
  )))

  # check if ggeffects objects works
  pr <- predict_response(m, c("time", "coffee"), margin = "marginalmeans")
  out <- test_predictions(
    pr,
    by = "coffee",
    engine = "emmeans",
    p_adjust = "tukey"
  )
  expect_equal(
    out$Contrast,
    c(-1.92766, 1.92766, -3.85532, -5.78298, -5.78298, 0),
    tolerance = 1e-3
  )
  expect_equal(
    out$p.value,
    c(0.59923, 0.59923, 0.13394, 0.01235, 0.01235, 1),
    tolerance = 1e-3
  )
  expect_identical(
    out$time,
    c(
      "morning-afternoon",
      "morning-noon",
      "noon-afternoon",
      "morning-afternoon",
      "morning-noon",
      "noon-afternoon"
    )
  )

  # validate "by" against emmeans
  out1 <- test_predictions(m, "time", by = "coffee", engine = "emmeans")
  emm <- emmeans::emmeans(m, specs = "time", by = "coffee")
  out2 <- as.data.frame(emmeans::contrast(emm, method = "pairwise"))
  expect_equal(
    out1$Contrast,
    out2$estimate[c(2, 1, 3, 5, 4, 6)],
    tolerance = 1e-3
  )
  expect_identical(
    gsub("-", " - ", out1$time, fixed = TRUE),
    as.character(out2$contrast)[c(2, 1, 3, 5, 4, 6)]
  )
})


test_that("test_predictions, engine emmeans, consecutive and custom contrasts", {
  data(coffee_data, package = "ggeffects")
  m <- lm(alertness ~ time * coffee + sex, data = coffee_data)

  out1 <- test_predictions(
    m,
    "time",
    by = "coffee",
    engine = "emmeans",
    test = "consec"
  )
  em_time.coffee <- emmeans::emmeans(m, c("time", "coffee"))
  out2 <- as.data.frame(emmeans::contrast(
    em_time.coffee,
    method = "consec",
    by = "coffee"
  ))
  # works without setting engine
  out3 <- test_predictions(m, "time", by = "coffee", test = "consec")
  expect_equal(out1$Contrast, out2$estimate[c(2, 1, 4, 3)], tolerance = 1e-3)
  expect_equal(out1$Contrast, out3$Contrast, tolerance = 1e-3)
  expect_identical(
    gsub("-", " - ", out1$time, fixed = TRUE),
    as.character(out2$contrast)[c(2, 1, 4, 3)]
  )

  w.time <- data.frame(
    "wakeup vs later" = c(-2, 1, 1) / 2, # make sure each "side" sums to (+/-)1!
    "start vs end of day" = c(-1, 0, 1)
  )
  out1 <- test_predictions(
    m,
    "time",
    by = "coffee",
    engine = "emmeans",
    test = w.time
  )
  out2 <- as.data.frame(emmeans::contrast(
    em_time.coffee,
    method = w.time,
    by = "coffee"
  ))
  # works without setting engine
  out3 <- test_predictions(m, "time", by = "coffee", test = w.time)
  expect_equal(out1$Contrast, out2$estimate[c(2, 1, 4, 3)], tolerance = 1e-3)
  expect_equal(out1$Contrast, out3$Contrast, tolerance = 1e-3)
  expect_identical(out1$time, as.character(out2$contrast)[c(2, 1, 4, 3)])
})


test_that("test_predictions, engine emmeans, condition is respected", {
  set.seed(42)
  d <- data.frame(
    x = rnorm(800, 2),
    g = factor(sample(c("a", "b", "c"), 800, TRUE)),
    h = factor(sample(c("u", "v"), 800, TRUE, prob = c(0.3, 0.7)))
  )
  d$y <- rbinom(
    800,
    1,
    stats::plogis(-1 + 0.6 * d$x + 0.5 * (d$g == "b") + 1.5 * (d$h == "v"))
  )
  m <- glm(y ~ x + g + h, family = binomial(), data = d)

  # contrasts of categorical focal term
  em <- emmeans::emmeans(m, "g", at = list(x = 0), regrid = "response")
  em <- as.data.frame(emmeans::contrast(
    em,
    method = "pairwise",
    adjust = "none"
  ))
  out1 <- test_predictions(m, "g", condition = c(x = 0))
  expect_equal(out1$Contrast, em$estimate, tolerance = 1e-6)
  # same when passing a ggeffects object
  pr <- predict_response(
    m,
    "g",
    condition = c(x = 0),
    margin = "marginalmeans",
    verbose = FALSE
  )
  out2 <- test_predictions(pr)
  expect_equal(out2$Contrast, em$estimate, tolerance = 1e-6)

  # slopes
  em <- as.data.frame(emmeans::emtrends(
    m,
    "x",
    var = "x",
    at = list(g = "b", h = "v"),
    regrid = "response"
  ))
  out <- test_predictions(m, "x", condition = c(g = "b", h = "v"))
  expect_equal(out$Slope, em$x.trend, tolerance = 1e-6)

  # without condition, unchanged
  em <- emmeans::emmeans(m, "g", regrid = "response")
  em <- as.data.frame(emmeans::contrast(
    em,
    method = "pairwise",
    adjust = "none"
  ))
  expect_equal(test_predictions(m, "g")$Contrast, em$estimate, tolerance = 1e-6)
})

test_that("test_predictions, engine emmeans, margin average works", {
  skip_if(getRversion() < "4.5.0")
  d <- na.omit(datasets::penguins)
  m <- lm(body_mass ~ flipper_len + sex + species, data = d)
  out <- test_predictions(m, "species", margin = "average")
  em <- as.data.frame(emmeans::contrast(
    emmeans::emmeans(m, ~species, weights = "proportional"),
    method = "pairwise",
    adjust = "none"
  ))
  expect_equal(out$Contrast, em$estimate, tolerance = 1e-4)
  # logistic regression: contrasts of averaged counterfactual predictions
  # on the response scale
  d$heavy <- as.integer(d$body_mass > 4000)
  m <- glm(heavy ~ flipper_len + sex + species, data = d, family = binomial())
  out <- test_predictions(m, "species", margin = "average")
  mu <- vapply(levels(d$species), function(i) {
    d$species <- factor(i, levels = levels(d$species))
    mean(stats::predict(m, newdata = d, type = "response"))
  }, numeric(1))
  expect_equal(
    out$Contrast,
    c(mu[1] - mu[2], mu[1] - mu[3], mu[2] - mu[3]),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})

test_that("test_predictions, engine emmeans, log-transformed response (#594)", {
  dat <- mtcars
  dat$am_cat <- as.factor(dat$am)
  m <- lm(log(disp) ~ am_cat, data = dat)
  out <- test_predictions(m, "am_cat")
  # difference of the back-transformed predictions
  pr <- ggpredict(m, "am_cat", verbose = FALSE)
  expect_equal(
    out$Contrast,
    pr$predicted[1] - pr$predicted[2],
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  # delta-method confidence interval on the response scale
  expect_equal(
    c(out$Contrast, out$conf.low, out$conf.high),
    c(142.8662, 76.7045, 209.0278),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})
