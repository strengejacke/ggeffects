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
  expect_equal(sort(attributes(out1)$standard_error), sort(attributes(out2)$standard_error), tolerance = 1e-3)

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
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-3)
  expect_equal(attributes(out1)$standard_error, attributes(out2)$standard_error, tolerance = 1e-3)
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

test_that("test_predictions, engine ggeffects, standard errors include covariances", {
  set.seed(123)
  n <- 200
  contrast_data <- data.frame(
    x = rnorm(n),
    z = rnorm(n, 1),
    f = factor(sample(c("a", "b", "c"), n, replace = TRUE)),
    id = gl(20, 10)
  )
  eta <- 0.5 * contrast_data$x + c(0, 1, -0.5)[as.integer(contrast_data$f)]
  contrast_data$y <- eta + rnorm(n) * exp(contrast_data$x / 2)
  contrast_data$y_positive <- exp(contrast_data$y / 4)
  contrast_data$binary <- rbinom(n, 1, plogis(eta))
  contrast_data$count <- rpois(n, exp(1 + eta / 2))

  # reference: standard errors of all pairwise differences with the delta method
  contrast_se <- function(m, newdata, derivative, v = vcov(m)) {
    X <- model.matrix(~ x * f + z, newdata)
    gradient <- derivative(drop(X %*% coef(m))) * X
    index <- utils::combn(nrow(newdata), 2)
    differences <- gradient[index[1, ], ] - gradient[index[2, ], ]
    unname(sqrt(diag(differences %*% v %*% t(differences))))
  }
  newdata <- expand.grid(x = c(-1, 1), f = c("a", "b", "c"), z = mean(contrast_data$z))
  focal <- c("x [-1,1]", "f")
  models <- list(
    lm(y ~ x * f + z, data = contrast_data),
    lm(log(y_positive) ~ x * f + z, data = contrast_data),
    glm(binary ~ x * f + z, data = contrast_data, family = binomial()),
    glm(count ~ x * f + z, data = contrast_data, family = poisson())
  )
  derivatives <- list(function(x) rep(1, length(x)), exp, dlogis, exp)
  for (i in seq_along(models)) {
    m <- models[[i]]
    expected <- contrast_se(m, newdata, derivatives[[i]])
    pr <- ggpredict(m, focal, verbose = FALSE)
    out <- test_predictions(pr, engine = "ggeffects", verbose = FALSE)
    expect_equal(sort(attributes(out)$standard_error), sort(expected), tolerance = 1e-3)

    # interaction contrasts, emmeans returns them on the log scale for the second model
    if (i != 2) {
      pr_interaction <- ggpredict(m, rev(focal), verbose = FALSE)
      out1 <- test_predictions(pr_interaction, engine = "ggeffects", test = "interaction", verbose = FALSE)
      out2 <- test_predictions(pr_interaction, engine = "emmeans", test = "interaction", verbose = FALSE)
      expect_equal(sort(attributes(out1)$standard_error), sort(attributes(out2)$standard_error), tolerance = 1e-3)
    }

    # user-defined covariance matrix, for predictions or for contrasts
    v <- vcov(m) * 4
    v[1, ] <- v[, 1] <- v[1, ] / 2
    expected <- contrast_se(m, newdata, derivatives[[i]], v)
    out <- test_predictions(ggpredict(m, focal, vcov = v, verbose = FALSE), engine = "ggeffects", verbose = FALSE)
    expect_equal(sort(attributes(out)$standard_error), sort(expected), tolerance = 1e-3)
    out <- test_predictions(pr, engine = "ggeffects", vcov = v, verbose = FALSE)
    expect_equal(sort(attributes(out)$standard_error), sort(expected), tolerance = 1e-3)
  }

  # model without intercept, standard error is zero at the origin
  m <- lm(y ~ 0 + x, data = contrast_data)
  out <- test_predictions(ggpredict(m, "x [0,1]", verbose = FALSE), engine = "ggeffects", verbose = FALSE)
  expect_equal(attributes(out)$standard_error, sqrt(vcov(m)[1, 1]), tolerance = 1e-4, ignore_attr = TRUE)

  skip_if_not_installed("lme4")
  # `predict()` approximates the covariance matrix, hence the higher tolerance
  m <- suppressMessages(lme4::glmer(count ~ x + z + (1 | id), data = contrast_data, family = poisson()))
  out <- test_predictions(ggpredict(m, "x [-1,1]", verbose = FALSE), engine = "ggeffects", verbose = FALSE)
  X <- cbind(1, c(-1, 1), mean(contrast_data$z))
  difference <- c(-1, 1) %*% (exp(drop(X %*% lme4::fixef(m))) * X)
  expected <- sqrt(drop(difference %*% as.matrix(vcov(m)) %*% t(difference)))
  expect_equal(attributes(out)$standard_error, expected, tolerance = 0.05)
})

test_that("test_predictions, engine ggeffects, covariances match the predictions", {
  skip_if_not_installed("emmeans")
  standard_error <- function(x, ...) {
    out <- test_predictions(x, engine = "ggeffects", ..., verbose = FALSE)
    attributes(out)$standard_error[order(abs(out$Contrast))]
  }
  data(iris)
  m <- lm(Sepal.Width ~ Sepal.Length * Species, data = iris)
  pr <- ggpredict(m, c("Sepal.Length [5,6]", "Species"))
  # other order of the predictions
  expect_equal(standard_error(pr[order(-pr$predicted), ]), standard_error(pr), tolerance = 1e-6)
  # interaction contrasts of additive models are zero for all coefficients
  m1 <- lm(Sepal.Width ~ Sepal.Length + Species, data = iris)
  out <- test_predictions(
    ggpredict(m1, c("Sepal.Length [5,6]", "Species")),
    engine = "ggeffects",
    test = "interaction"
  )
  expect_equal(out$Contrast, c(0, 0, 0), tolerance = 1e-10)
  expect_identical(out$p.value, rep(NA_real_, 3))
  # response with small values, averaged predictions have other standard errors
  iris$small <- iris$Sepal.Width / 10000
  iris$size <- cut(iris$Petal.Length, c(0, 4.5, 7), labels = c("small", "large"))
  m2 <- lm(small ~ size * Sepal.Length, data = iris)
  pr2 <- predict_response(m2, "size", margin = "empirical")
  expect_equal(standard_error(pr2), sqrt(sum(pr2$std.error^2)), tolerance = 1e-4)
  # tests of single predictions ignore `vcov`, like their confidence intervals
  out <- test_predictions(pr, engine = "ggeffects", test = NULL, vcov = "HC3")
  expect_equal(attributes(out)$standard_error, pr$std.error, tolerance = 1e-6)
  # no standard errors
  expect_error(
    test_predictions(ggpredict(m, "Species", ci_level = NA), engine = "ggeffects"),
    regex = "Could not extract standard errors"
  )

  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  # split-plot design, the focal term is also part of the random effects
  data(Oats, package = "nlme")
  m <- lme4::lmer(yield ~ Variety + nitro + (1 | Block:Variety) + (1 | Block), data = Oats)
  pr <- ggpredict(m, "Variety")
  difference <- c(0, 1, 0, 0)
  expect_equal(standard_error(pr)[1], sqrt(drop(difference %*% as.matrix(vcov(m)) %*% difference)), tolerance = 1e-3)
})

test_that("test_predictions, engine ggeffects, robust variances of zero", {
  skip_if_not_installed("sandwich")
  pairs_of_levels <- utils::combn(6, 2)
  grid <- cbind(1, rbind(0, diag(5)))
  contrasts <- grid[pairs_of_levels[1, ], ] - grid[pairs_of_levels[2, ], ]
  # the first four levels have one observation. The difference between two of these
  # levels has no robust variance
  no_variance <- pairs_of_levels[2, ] < 5
  robust_se <- function(model, ...) {
    out <- suppressWarnings(test_predictions(ggpredict(model, ...), engine = "ggeffects", vcov = "HC1"))
    as.vector(attributes(out)$standard_error)
  }
  for (i in c(1:5, 8)) {
    set.seed(i)
    single_data <- data.frame(level = factor(c(1:4, rep(5:6, c(3, 8)))), y = rnorm(15, 100, 30))
    m1 <- lm(y ~ level, data = single_data)
    variance <- rowSums((contrasts %*% sandwich::vcovHC(m1, type = "HC1")) * contrasts)
    expect_equal(robust_se(m1, "level"), ifelse(no_variance, NA, sqrt(abs(variance))), tolerance = 1e-5)
    expect_true(all(is.na(robust_se(m1, "level [1:4]"))))

    # rounding errors are larger if a covariate is far from zero
    single_data$year <- c(rep(2008, 4), sample(2000:2016, 11, replace = TRUE))
    single_data$year0 <- single_data$year - 2008
    m2 <- lm(y ~ level + year, data = single_data)
    m3 <- lm(y ~ level + year0, data = single_data)
    variance <- rowSums((contrasts %*% sandwich::vcovHC(m3, type = "HC1")[1:6, 1:6]) * contrasts)
    out <- robust_se(m2, "level", condition = c(year = 2008))
    expect_equal(out, ifelse(no_variance, NA, sqrt(abs(variance))), tolerance = 1e-5)
  }
  # "HC3" is not defined for these levels
  expect_message(
    {
      out <- suppressWarnings(test_predictions(ggpredict(m1, "level"), engine = "ggeffects", vcov = "HC3"))
    },
    regex = "Could not compute standard errors"
  )
  expect_true(all(is.na(attributes(out)$standard_error)))
  # the default covariance matrix
  out1 <- test_predictions(ggpredict(m1, "level"), engine = "ggeffects")
  out2 <- test_predictions(ggpredict(m1, "level"), engine = "ggeffects", vcov = TRUE)
  expect_equal(attributes(out2)$standard_error, attributes(out1)$standard_error, tolerance = 1e-6)

  # variances can be negative for two-way clusters
  set.seed(4)
  cluster_data <- data.frame(
    y = rnorm(30),
    level = factor(rep(1:3, 10)),
    z = rnorm(30),
    cluster1 = sample.int(3, 30, TRUE),
    cluster2 = sample.int(3, 30, TRUE)
  )
  m4 <- lm(y ~ level + z, data = cluster_data)
  vcov_cluster <- suppressWarnings(sandwich::vcovCL(m4, cluster = cluster_data[c("cluster1", "cluster2")]))
  out <- test_predictions(ggpredict(m4, "level"), engine = "ggeffects", vcov = vcov_cluster)
  expect_equal(
    as.vector(attributes(out)$standard_error),
    c(NA, sqrt(vcov_cluster["level3", "level3"]), NA),
    tolerance = 1e-5
  )
})


test_that("test_predictions, engine ggeffects, marginal means of glm() models", {
  skip_if_not_installed("effects")
  skip_if_not_installed("emmeans")
  titanic <- as.data.frame(datasets::Titanic)
  m <- glm(Survived ~ Class + Sex + Age, data = titanic, weights = Freq, family = binomial())
  for (marginal_means in c(ggemmeans, ggeffect)) {
    pr <- marginal_means(m, "Class")
    out <- test_predictions(pr, engine = "ggeffects", test = "contrast")
    expected <- pr$std.error * pr$predicted * (1 - pr$predicted)
    expect_equal(as.vector(attributes(out)$standard_error), expected, tolerance = 1e-5)
    expect_message(
      test_predictions(pr, engine = "ggeffects", vcov = "HC1"),
      regex = "do not consider"
    )
  }
  # intervals based on the normal distribution
  data(efc, package = "ggeffects")
  efc$e42dep <- as.factor(efc$e42dep)
  efc$c161sex <- as.factor(efc$c161sex)
  m <- MASS::glm.nb(neg_c_7 ~ e42dep + c161sex, data = efc, na.action = stats::na.omit)
  pr <- ggeffect(m, "e42dep")
  out <- test_predictions(pr, engine = "ggeffects", test = "contrast")
  expect_equal(as.vector(attributes(out)$standard_error), pr$std.error * pr$predicted, tolerance = 1e-5)
})


test_that("test_predictions, engine ggeffects, ggeffect() objects", {
  skip_if_not_installed("effects")
  data(mtcars)
  m <- glm(am ~ wt, data = mtcars, family = binomial())
  out <- test_predictions(ggeffect(m, "wt [2,3,4]"), engine = "ggeffects")
  expected <- test_predictions(ggpredict(m, "wt [2,3,4]"), engine = "ggeffects")
  expect_equal(out$Contrast, expected$Contrast, tolerance = 1e-5)
  expect_equal(attributes(out)$standard_error, attributes(expected)$standard_error, tolerance = 1e-5)
})
