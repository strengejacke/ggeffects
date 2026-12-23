skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("marginaleffects")
skip_if_not_installed("emmeans")
skip_if_not_installed("datawizard")

test_that("test_predictions, engine ggeffects, linear models", {
  data(efc, package = "ggeffects")
  efc$c172code <- as.factor(efc$c172code)
  efc$c161sex <- as.factor(efc$c161sex)
  efc$e15relat <- as.factor(efc$e15relat)
  efc$e42dep <- as.factor(efc$e42dep)
  levels(efc$c161sex) <- c("male", "female")

  # single focal term
  m <- lm(barthtot ~ c12hour + neg_c_7 + c161sex + c172code, data = efc)

  # categorical
  pr <- ggemmeans(m, "c172code")
  out1 <- test_predictions(pr, engine = "ggeffects")
  out2 <- test_predictions(m, "c172code", engine = "emmeans")
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(
    attributes(out1)$standard_error,
    attributes(out2)$standard_error,
    tolerance = 1e-1
  )
  expect_identical(out1$c172code, out2$c172code)

  # multiple focal terms, interaction
  m <- lm(barthtot ~ c12hour + neg_c_7 + c161sex * c172code, data = efc)

  # categorical
  pr <- ggemmeans(m, c("c172code", "c161sex"))
  out1 <- test_predictions(pr, engine = "ggeffects")
  out2 <- test_predictions(m, c("c172code", "c161sex"), engine = "emmeans")
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-2)
  expect_identical(out1$c172code, out2$c172code)
  expect_equal(
    attributes(out1)$standard_error[1:2],
    attributes(out2)$standard_error[1:2],
    tolerance = 1e-1
  )

  # difference-in-difference
  pr <- ggemmeans(m, c("c172code", "c161sex"))
  out1 <- test_predictions(pr, engine = "ggeffects", test = "interaction")
  out2 <- test_predictions(
    m,
    c("c172code", "c161sex"),
    engine = "emmeans",
    test = "interaction"
  )
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-2)
  expect_identical(out1$c172code, out2$c172code)
  expect_identical(out1$c172code, c("1-2", "1-3", "2-3"))
  expect_identical(
    out1$c161sex,
    c("male and female", "male and female", "male and female")
  )
  expect_identical(attributes(out1)$test, "interaction")
  expect_equal(
    attributes(out1)$standard_error,
    attributes(out2)$standard_error,
    tolerance = 1e-1
  )

  # interaction categorical * numeric
  m <- lm(barthtot ~ c12hour + neg_c_7 * c161sex, data = efc)
  pr <- ggemmeans(m, c("c161sex", "neg_c_7"))
  out1 <- test_predictions(pr, engine = "ggeffects")
  out2 <- test_predictions(m, c("c161sex", "neg_c_7"), engine = "emmeans")
  expect_equal(out1$Contrast[1:2], out2$Contrast[1:2], tolerance = 1e-3)
  expect_equal(
    out1$conf.low,
    c(
      6.1644,
      5.86451,
      14.73015,
      2.51274,
      4.69154,
      11.28046,
      -3.62851,
      5.29921,
      -4.14491,
      3.18193,
      12.19047,
      -6.30176,
      2.00504,
      2.28462,
      9.13784
    ),
    tolerance = 1e-3
  )
  expect_equal(
    attributes(out1)$standard_error,
    c(
      1.62161,
      1.65229,
      1.89761,
      2.71915,
      2.16782,
      2.89225,
      1.93083,
      2.14453,
      2.87483,
      2.43774,
      2.61026,
      2.62943,
      3.05993,
      2.81282,
      3.40259
    ),
    tolerance = 1e-3
  )

  # difference-in-difference
  pr <- ggemmeans(m, c("c161sex", "neg_c_7"))
  out1 <- test_predictions(pr, engine = "ggeffects", test = "interaction")
  out2 <- test_predictions(
    m,
    c("c161sex", "neg_c_7"),
    engine = "emmeans",
    test = "interaction"
  )
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(
    out1$conf.low,
    c(-8.13332, -7.70486, -10.28511),
    tolerance = 1e-3
  )
  ## FIXME: SEs are larger than for emmeans
  expect_equal(
    attributes(out1)$standard_error,
    c(3.46306, 3.26221, 3.89597),
    tolerance = 1e-3
  )
})


test_that("test_predictions, engine ggeffects, glm", {
  set.seed(123)
  dat <- data.frame(
    outcome = rbinom(n = 100, size = 1, prob = 0.35),
    var_binom = as.factor(rbinom(n = 100, size = 1, prob = 0.2)),
    var_cont = rnorm(n = 100, mean = 10, sd = 7),
    groups = sample(letters[1:2], size = 100, replace = TRUE)
  )
  m <- glm(
    outcome ~ var_binom * groups + var_cont,
    data = dat,
    family = binomial()
  )

  pr <- predict_response(m, c("var_binom", "groups"), verbose = FALSE)
  out1 <- test_predictions(pr, engine = "ggeffects")
  out2 <- test_predictions(m, c("var_binom", "groups"), engine = "emmeans")
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-3)
  expect_equal(
    attributes(out1)$standard_error,
    attributes(out2)$standard_error,
    tolerance = 1e-3
  )

  pr <- predict_response(m, c("var_binom", "groups"), verbose = FALSE)
  out1 <- test_predictions(pr, engine = "ggeffects", test = "interaction")
  out2 <- test_predictions(
    m,
    c("var_binom", "groups"),
    engine = "emmeans",
    test = "interaction"
  )
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-2)
  expect_equal(
    attributes(out1)$standard_error,
    attributes(out2)$standard_error,
    tolerance = 1e-2
  )
})


test_that("test_predictions, engine ggeffects, by-arg and printing levels with dots", {
  set.seed(123)
  dat <- data.frame(
    outcome = rnorm(n = 100),
    x1 = as.factor(sample(c("1. Generation", "2nd Gen", "Gen. 3."), 100, TRUE)),
    x2 = as.factor(sample.int(2, 100, TRUE, prob = c(0.6, 0.4))),
    x3 = as.factor(sample(letters[1:2], 100, TRUE, prob = c(0.3, 0.7)))
  )
  m <- lm(outcome ~ x1 * x2, data = dat)

  pr <- ggpredict(m, c("x1", "x2"))
  out1 <- test_predictions(pr, engine = "ggeffects")
  out2 <- test_predictions(m, c("x1", "x2"), engine = "emmeans")
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-2)
  expect_snapshot(print(out1))

  out1 <- test_predictions(pr, engine = "ggeffects", by = "x2")
  out2 <- test_predictions(m, c("x1", "x2"), engine = "emmeans", by = "x2")
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-2)
  expect_snapshot(print(out1))

  m <- lm(outcome ~ x1 * x2 * x3, data = dat)

  pr <- ggpredict(m, c("x1", "x2", "x3"))
  out1 <- test_predictions(pr, engine = "ggeffects")
  out2 <- test_predictions(m, c("x1", "x2", "x3"), engine = "emmeans")
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-2)
  expect_snapshot(print(out1))

  out1 <- test_predictions(pr, engine = "ggeffects", by = c("x2", "x3"))
  expect_snapshot(print(out1))

  # type = "simulate" works with test-predictions
  m <- lm(outcome ~ x1 * x2, data = dat)
  set.seed(123)
  pr <- ggpredict(m, c("x1", "x2"), type = "simulate")
  out <- test_predictions(pr, by = "x1")
  expect_identical(attributes(out)$engine, "ggeffects")
  expect_snapshot(print(out))
  expect_error(
    test_predictions(pr, by = "x1", test = "consecutive"),
    regex = "Invalid option for argument `test`"
  )
})


test_that("test_predictions, engine ggeffects, by-arg and column order", {
  data(coffee_data, package = "ggeffects")
  # Median split
  coffee_data$alertness_d <- datawizard::categorize(
    coffee_data$alertness,
    lowest = 0
  )
  coffee_data$treatment <- coffee_data$coffee
  m <- glm(
    alertness_d ~ time * treatment,
    data = coffee_data,
    family = binomial()
  )
  pr <- predict_response(m, terms = c("time", "treatment"))
  out1 <- test_predictions(pr, by = "time", engine = "ggeffects")
  out2 <- test_predictions(pr, by = "time", engine = "emmeans")
  expect_identical(colnames(out1)[1:3], colnames(out2)[1:3])
  expect_snapshot(print(out1))
  expect_snapshot(print(out2))
  expect_equal(out1$Contrast, out2$Contrast, tolerance = 1e-3)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-3)
  expect_equal(
    attributes(out1)$standard_error,
    attributes(out2)$standard_error,
    tolerance = 1e-3
  )
})


test_that("test_predictions, engine ggeffects, Bayes", {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_not_installed("rstanarm")

  set.seed(1234)
  dat <- data.frame(
    outcome = rbinom(n = 100, size = 1, prob = 0.35),
    var_binom = as.factor(rbinom(n = 100, size = 1, prob = 0.3)),
    var_cont = rnorm(n = 100, mean = 10, sd = 7),
    groups = sample(letters[1:2], size = 100, replace = TRUE)
  )

  m1 <- glm(
    outcome ~ var_binom * groups + var_cont,
    data = dat,
    family = binomial()
  )
  m2 <- insight::download_model("stanreg_bernoulli_1")
  # silence warning "namespace 'cmdstanr' is not available and has been replaced"
  m3 <- suppressWarnings(insight::download_model("brms_bernoulli_1"))

  skip_if(is.null(m2) || is.null(m3))

  pr1 <- predict_response(m1, c("var_binom", "groups"), verbose = FALSE)
  pr2 <- suppressWarnings(predict_response(m2, c("var_binom", "groups")))
  expect_message(
    {
      pr3 <- predict_response(m3, c("var_binom", "groups"))
    },
    regex = "Some of the focal terms are of type `character`"
  )

  out1 <- test_predictions(pr1, engine = "ggeffects")
  out2 <- test_predictions(pr2, engine = "ggeffects")
  out3 <- test_predictions(pr3, engine = "ggeffects")

  expect_equal(out1$Contrast[1:3], out2$Contrast[1:3], tolerance = 1e-1)
  expect_equal(out2$Contrast[1:3], out3$Contrast[1:3], tolerance = 1e-1)
  expect_equal(out1$conf.low[1:3], out2$conf.low[1:3], tolerance = 1e-1)
  expect_equal(out2$conf.low[1:3], out3$conf.low[1:3], tolerance = 1e-1)
})


skip_if_not_installed("withr")
withr::with_environment(
  new.env(),
  test_that("test_predictions, gamm4 works with engine = ggeffects", {
    skip_on_cran()
    unloadNamespace("gam")
    skip_if_not_installed("gamm4")
    skip_if_not_installed("mgcv")
    skip_if_not_installed("lme4")

    set.seed(123)
    dat <- mgcv::gamSim(1, n = 400, scale = 2) ## simulate 4 term additive truth
    dat$fac <- fac <- as.factor(sample.int(20, 400, replace = TRUE))
    dat$y <- dat$y + model.matrix(~ fac - 1) %*% rnorm(20) * 0.5

    set.seed(123)
    m1 <- gamm4::gamm4(y ~ s(x0) + x1 + s(x2), data = dat, random = ~ (1 | fac))
    pr <- predict_response(m1, "x1 [0.1, 0.5, 0.8]")
    out <- test_predictions(pr, engine = "ggeffects")
    expect_equal(
      out$Contrast,
      c(-2.50769, -4.38845, -1.88076),
      tolerance = 1e-3
    )
  })
)

test_that("test_predictions, engine ggeffects, transformed response", {
  skip_if_not_installed("emmeans")
  # https://github.com/strengejacke/ggeffects/issues/594
  dat <- mtcars
  dat$am_cat <- as.factor(dat$am)
  m1 <- lm(log(disp) ~ am_cat, data = dat)
  m2 <- lm(sqrt(disp + 1) ~ am_cat, data = dat)
  for (m in list(m1, m2)) {
    out <- test_predictions(ggpredict(m, "am_cat", verbose = FALSE), engine = "ggeffects")
    ref <- as.data.frame(stats::confint(
      emmeans::contrast(emmeans::emmeans(m, "am_cat", regrid = "response"), "pairwise")
    ))
    expect_equal(out$Contrast, ref$estimate, tolerance = 1e-4, ignore_attr = TRUE)
    expect_equal(out$conf.low, ref$lower.CL, tolerance = 1e-4, ignore_attr = TRUE)
    expect_equal(out$conf.high, ref$upper.CL, tolerance = 1e-4, ignore_attr = TRUE)
  }
})

test_that("test_predictions, engine ggeffects, four focal terms", {
  set.seed(123)
  d <- expand.grid(a = c("a1", "a2"), b = c("b1", "b2"), c = c("c1", "c2"), e = c("e1", "e2"))
  d <- d[rep(seq_len(nrow(d)), each = 5), ]
  d$y <- rnorm(nrow(d)) + as.numeric(d$a) + 2 * as.numeric(d$e)
  m <- lm(y ~ a * b * c * e, data = d)
  pr <- ggpredict(m, c("a", "b", "c", "e"))
  out <- test_predictions(pr, engine = "ggeffects")
  # 16 cells give 120 pairwise comparisons
  expect_identical(nrow(out), 120L)
  # contrast of first and last cell
  key <- out$a == "a1-a2" & out$b == "b1-b2" & out$c == "c1-c2" & out$e == "e1-e2"
  p1 <- pr$predicted[pr$x == "a1" & pr$group == "b1" & pr$facet == "c1" & pr$panel == "e1"]
  p2 <- pr$predicted[pr$x == "a2" & pr$group == "b2" & pr$facet == "c2" & pr$panel == "e2"]
  expect_equal(out$Contrast[key], p1 - p2, tolerance = 1e-6)
})

test_that("test_predictions, engine ggeffects, focal term named group", {
  data(mtcars)
  mtcars$group <- mtcars$wt
  m <- lm(mpg ~ group * hp, data = mtcars)
  pr <- ggpredict(m, c("group [2,3]", "hp [100,200]"))
  out <- as.data.frame(pr, terms_to_colnames = TRUE)
  expect_named(out, c("group", "predicted", "std.error", "conf.low", "conf.high", "hp"))
  out <- test_predictions(pr, engine = "ggeffects")
  expect_identical(out$group, c("2-2", "2-3", "2-3", "2-3", "3-2", "3-3"))
  expect_equal(out$Contrast[1], pr$predicted[1] - pr$predicted[2], tolerance = 1e-6)
  # one focal term
  m <- glm(vs ~ group, data = mtcars, family = binomial())
  pr <- ggpredict(m, "group [2,3]")
  out <- as.data.frame(pr, terms_to_colnames = TRUE)
  expect_named(out, c("group", "predicted", "std.error", "conf.low", "conf.high"))
  out <- test_predictions(pr, engine = "ggeffects")
  expect_equal(out$Contrast, pr$predicted[1] - pr$predicted[2], tolerance = 1e-6)
})
