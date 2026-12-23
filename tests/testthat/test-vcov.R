skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("sandwich")

test_that("ggpredict, vcov can be own function", {
  # example taken from "?clubSandwich::vcovCR"
  m <- 8
  cluster <- factor(rep(LETTERS[1:m], 3 + rpois(m, 5)))
  n <- length(cluster)
  X <- matrix(rnorm(3 * n), n, 3)
  nu <- rnorm(m)[cluster]
  e <- rnorm(n)
  y <- X %*% c(0.4, 0.3, -0.3) + nu + e
  dat <- data.frame(y, X, cluster, row = 1:n)

  # fit linear model
  model_vcov <- lm(y ~ X1 + X2 + X3, data = dat)
  out1 <- ggpredict(model_vcov, "X1", vcov = "HC0")
  out2 <- ggpredict(model_vcov, "X1", vcov = sandwich::vcovHC, vcov_args = list(type = "HC0"))
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-4)

  expect_message(
    ggeffect(model_vcov, "X1", vcov = "HC0"),
    "The following arguments are not supported"
  )

  # test clubsandwich
  skip_if_not_installed("clubSandwich")
  out1 <- ggpredict(
    model_vcov, "X1",
    vcov = clubSandwich::vcovCR,
    vcov_args = list(type = "CR0", cluster = dat$cluster)
  )
  out2 <- ggpredict(model_vcov, "X1", vcov = "CR0", vcov_args = list(cluster = dat$cluster))
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-4)
})


test_that("ggemmeans, vcov can be own function", {
  skip_if_not_installed("emmeans")

  # example taken from "?clubSandwich::vcovCR"
  set.seed(1234)
  m <- 8
  cluster <- factor(rep(LETTERS[1:m], 3 + rpois(m, 5)))
  n <- length(cluster)
  X <- matrix(rnorm(3 * n), n, 3)
  nu <- rnorm(m)[cluster]
  e <- rnorm(n)
  y <- X %*% c(0.4, 0.3, -0.3) + nu + e
  dat <- data.frame(y, X, cluster, row = 1:n)

  # fit linear model
  model_vcov <- lm(y ~ X1 + X2 + X3, data = dat)

  out1 <- ggemmeans(model_vcov, "X1", vcov = "HC0")
  out2 <- ggemmeans(model_vcov, "X1", vcov = sandwich::vcovHC, vcov_args = list(type = "HC0"))
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 1e-4)

  out3 <- ggemmeans(model_vcov, "X1", vcov = sandwich::vcovHC(model_vcov, type = "HC0"))
  expect_equal(out1$conf.low, out3$conf.low, tolerance = 1e-4)

  data(iris)
  fit <- lm(Sepal.Length ~ Species, data = iris)
  out <- predict_response(fit, terms = "Species", margin = "marginalmeans")
  expect_equal(out$conf.low, c(4.86213, 5.79213, 6.44413), tolerance = 1e-4)
  out <- predict_response(fit, terms = "Species", vcov = "HC3", margin = "marginalmeans")
  expect_equal(out$conf.low, c(4.906485, 5.790275, 6.408479), tolerance = 1e-4)
  out2 <- predict_response(fit, terms = "Species", vcov = sandwich::vcovHC, margin = "marginalmeans")
  expect_equal(out$conf.low, out2$conf.low, tolerance = 1e-4)
  vc <- sandwich::vcovHC(fit, type = "HC3")
  out3 <- as.data.frame(emmeans::emmeans(fit, "Species", vcov = vc))
  expect_equal(out$conf.low, out3$lower.CL, tolerance = 1e-4)
})


test_that("ggpredict, CI based on robust SE", {
  data(iris)
  fit <- lm(Sepal.Length ~ Species, data = iris)
  out <- ggpredict(fit, terms = "Species", vcov = "HC1")
  expect_equal(out$conf.low, c(4.90749, 5.79174, 6.41028), tolerance = 1e-4)
  out2 <- ggpredict(fit, terms = "Species", vcov = "HC1")
  expect_equal(out$conf.low, out2$conf.low, tolerance = 1e-4)
})


test_that("ggemmeans and clubsandwich", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("clubSandwich")
  data(mtcars)
  fit <- lm(mpg ~ hp + as.factor(cyl), data = mtcars)
  mtcars$gear <- as.factor(mtcars$gear)
  out <- ggemmeans(
    fit,
    terms = "cyl",
    vcov = clubSandwich::vcovCR(fit, type = "CR0", cluster = mtcars$gear)
  )
  expect_equal(out$conf.low, c(21.60913, 17.71294, 14.6084), tolerance = 1e-4)
})

test_that("robust SE with held-constant character predictor and poly()", {
  skip_if_not_installed("sandwich")
  set.seed(1)
  d <- data.frame(
    x = rnorm(100), z = rnorm(100), t = runif(100, 1, 3), g = rep(c("a", "b"), 50),
    stringsAsFactors = FALSE
  )
  d$y <- d$x + 0.5 * d$x^2 + (d$g == "b") + rnorm(100)
  d$gf <- factor(d$g)
  formulas <- c(
    "y ~ poly(x, 2) + %s",
    "y ~ poly(x, 2) * %s",
    "y ~ poly(x, 2) + offset(log(t)) + %s + scale(z)"
  )
  for (f in formulas) {
    fit_chr <- glm(stats::as.formula(sprintf(f, "g")), data = d)
    fit_fct <- glm(stats::as.formula(sprintf(f, "gf")), data = d)
    out_chr <- predict_response(fit_chr, "x [-1, 0, 1]", condition = c(g = "a"), vcov = "HC3", verbose = FALSE)
    out_fct <- predict_response(fit_fct, "x [-1, 0, 1]", condition = c(gf = "a"), vcov = "HC3", verbose = FALSE)
    expect_equal(out_chr$predicted, out_fct$predicted, tolerance = 1e-4)
    expect_equal(out_chr$conf.low, out_fct$conf.low, tolerance = 1e-4)
    expect_equal(out_chr$conf.high, out_fct$conf.high, tolerance = 1e-4)
  }
})

test_that("robust SE for character predictors, factor levels in terms and two focal terms", {
  # the data grid stores levels in order of appearance ("b" before "a") or in
  # the order given in `terms`, the fitted model uses sorted levels
  set.seed(123)
  d <- data.frame(x = c("b", "c", sample(c("a", "b", "c"), 298, replace = TRUE)), z = rnorm(300))
  d$y <- c(a = 0, b = 1, c = -1)[d$x] + d$z + rnorm(300)
  d$yb <- rbinom(300, 1, stats::plogis(c(a = 0, b = 1, c = -1)[d$x] + 0.5 * d$z))
  d$xf <- factor(d$x)
  se_hc3 <- function(model, newdata) {
    tt <- stats::delete.response(stats::terms(model))
    X <- stats::model.matrix(tt, stats::model.frame(tt, newdata, xlev = model$xlevels))
    sqrt(rowSums((X %*% sandwich::vcovHC(model, type = "HC3")) * X))
  }
  m_chr <- lm(y ~ x + z, data = d)
  m_fct <- lm(y ~ xf + z, data = d)
  out <- predict_response(m_chr, "x", vcov = "HC3", verbose = FALSE)
  expected <- se_hc3(m_chr, data.frame(x = out$x, z = mean(d$z)))
  expect_equal(out$std.error, expected, tolerance = 1e-6, ignore_attr = TRUE)
  for (focal in c("xf [c, b, a]", "xf [b, c]")) {
    out <- predict_response(m_fct, focal, vcov = "HC3", verbose = FALSE)
    expected <- se_hc3(m_fct, data.frame(xf = out$x, z = mean(d$z)))
    expect_equal(out$std.error, expected, tolerance = 1e-6, ignore_attr = TRUE)
  }
  # glm, standard errors are sorted like the rows of the data grid
  m_glm <- glm(yb ~ xf + z, data = d, family = binomial())
  out <- predict_response(m_glm, c("xf", "z [-1, 1]"), vcov = "HC3", verbose = FALSE)
  z_values <- as.numeric(as.character(out$group))
  expected <- se_hc3(m_glm, data.frame(xf = out$x, z = z_values))
  expect_equal(out$std.error, expected, tolerance = 1e-6, ignore_attr = TRUE)
})


test_that("standard errors refer to the levels at which factors are held constant", {
  set.seed(123)
  n <- 300
  d <- data.frame(
    x = rnorm(n),
    f = factor(sample(c("a", "b", "c"), n, replace = TRUE, prob = c(0.2, 0.5, 0.3))),
    chr = sample(c("r", "k", "s"), n, replace = TRUE),
    ord = factor(sample(c("lo", "mid", "hi"), n, replace = TRUE), levels = c("lo", "mid", "hi"), ordered = TRUE),
    num = sample(c(1, 2, 7), n, replace = TRUE, prob = c(0.2, 0.5, 0.3)),
    stringsAsFactors = FALSE
  )
  d[["my f"]] <- d$f
  d$y <- d$x + (d$f == "b") + rnorm(n)
  # standard errors and square root of the diagonal of vcov(), compared to X V X'
  expect_se <- function(model, newdata, ...) {
    out <- predict_response(model, ..., vcov = stats::vcov(model), verbose = FALSE)
    tt <- stats::delete.response(stats::terms(model))
    X <- stats::model.matrix(tt, newdata, contrasts.arg = model$contrasts, xlev = model$xlevels)
    expected <- sqrt(rowSums((X %*% stats::vcov(model)) * X))
    expect_equal(out$std.error, expected, tolerance = 1e-6, ignore_attr = TRUE)
    expect_equal(sqrt(diag(vcov(out))), expected, tolerance = 1e-6, ignore_attr = TRUE)
  }
  ordered_level <- function(i) factor(i, levels = levels(d$ord), ordered = TRUE)

  m1 <- lm(y ~ x * f + chr, data = d)
  grid <- data.frame(x = 0:1, f = "b", chr = "s")
  expect_se(m1, grid, terms = "x [0,1]", condition = c(f = "b", chr = "s"))
  # most frequent levels
  m2 <- lm(y ~ x + f, data = d)
  expect_se(m2, data.frame(x = 0:1, f = "b"), terms = "x [0,1]", margin = "mean_mode")

  # ordered factors
  m3 <- lm(y ~ x + ord, data = d)
  expect_se(m3, data.frame(x = 0:1, ord = ordered_level("hi")), terms = "x [0,1]", condition = c(ord = "hi"))
  expect_se(m3, data.frame(x = mean(d$x), ord = ordered_level(c("lo", "mid", "hi"))), terms = "ord")

  # contrasts of the model
  m4 <- lm(y ~ x + f, data = d, contrasts = list(f = "contr.sum"))
  expect_se(m4, data.frame(x = 0:1, f = "b"), terms = "x [0,1]", condition = c(f = "b"))
  expect_se(m4, data.frame(x = mean(d$x), f = c("a", "b", "c")), terms = "f")
  m5 <- lm(y ~ x + `my f`, data = d, contrasts = list(`my f` = "contr.sum"))
  grid <- data.frame(x = mean(d$x), `my f` = c("a", "b", "c"), check.names = FALSE)
  suppressWarnings(expect_se(m5, grid, terms = "my f"))

  # numeric variables, converted to factor in the formula
  m6 <- lm(y ~ x + factor(num), data = d)
  expect_se(m6, data.frame(x = 0:1, num = 2), terms = "x [0,1]", margin = "mean_mode")
  expect_se(m6, data.frame(x = 0:1, num = 7), terms = "x [0,1]", condition = c(num = 7))
})


test_that("standard errors when factors are grouping variables or have unused levels", {
  skip_if_not_installed("nlme")
  data(Oats, package = "nlme")
  oats_subset <- as.data.frame(Oats)
  # different numbers of observations, so standard errors differ between levels
  drop_rows <- (oats_subset$Variety == "Victory" & oats_subset$nitro > 0.3) |
    (oats_subset$Variety == "Marvellous" & oats_subset$nitro == 0)
  oats_subset <- oats_subset[!drop_rows, ]
  lev <- c("Golden Rain", "Marvellous", "Victory")
  oats_subset$Variety <- factor(as.character(oats_subset$Variety), levels = c("unused", lev))
  oats_subset$ordered <- factor(as.character(oats_subset$Variety), levels = c("unused", lev), ordered = TRUE)
  expect_se <- function(model, mm, ...) {
    out <- ggpredict(model, ..., verbose = FALSE)
    expected <- sqrt(rowSums((mm %*% as.matrix(vcov(model))) * mm))
    expect_equal(out$std.error, expected, tolerance = 1e-6, ignore_attr = TRUE)
    expect_equal(sqrt(diag(vcov(out))), expected, tolerance = 1e-6, ignore_attr = TRUE)
  }
  grid <- data.frame(nitro = mean(oats_subset$nitro), Variety = factor(lev), ordered = factor(lev, ordered = TRUE))
  mm <- stats::model.matrix(~ nitro + Variety, grid)
  mm_ordered <- stats::model.matrix(~ nitro + ordered, grid)

  m1 <- nlme::gls(yield ~ nitro + Variety, data = oats_subset)
  expect_se(m1, mm, "Variety")
  m2 <- nlme::gls(yield ~ nitro + ordered, data = oats_subset)
  expect_se(m2, mm_ordered, "ordered")
  # factor is fixed effect and grouping variable
  m3 <- nlme::lme(yield ~ nitro + Variety, random = ~ 1 | Block / Variety, data = oats_subset)
  expect_se(m3, mm, "Variety")
  expect_se(m3, mm[3:2, ], "Variety [Victory,Marvellous]")
  mm[, "nitro"] <- 0
  expect_se(m3, mm[3, , drop = FALSE], "nitro [0]", condition = c(Variety = "Victory"))
})


test_that("vcov() has one row for each prediction, also for grouping variables", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  out <- ggpredict(m, c("Days [0,5]", "Subject [308,309,310]"), type = "random")
  expect_identical(dim(vcov(out)), c(6L, 6L))
})


test_that("rows of vcov() are in the order of the predictions", {
  data(mtcars)
  m <- lm(mpg ~ wt * factor(am) + hp * qsec, data = mtcars)
  for (focal in list(
    c("wt [3,2]", "am", "hp [200,100]"),
    c("wt [2,3]", "am [1,0]", "hp [200,100]", "qsec [18,16,17]")
  )) {
    out <- ggpredict(m, focal, verbose = FALSE)
    # these standard errors are from predict()
    expect_equal(sqrt(diag(vcov(out))), out$std.error, tolerance = 1e-6, ignore_attr = TRUE)
  }

  # models and arguments with standard errors from the covariance matrix
  d_order <- mtcars
  d_order$gear <- factor(d_order$gear, labels = c("three", "four", "five"))
  focal <- c("wt [2,3]", "hp [100,200]", "qsec [20,16]", "gear [five,three]")
  m <- lm(mpg ~ wt * hp + qsec + gear, data = d_order)
  for (i in list(focal, focal[-3])) {
    out <- ggpredict(m, i, verbose = FALSE)
    expect_equal(sqrt(diag(vcov(out))), out$std.error, tolerance = 1e-6, ignore_attr = TRUE)
    out <- ggpredict(m, i, vcov = 4 * stats::vcov(m), verbose = FALSE)
    expect_equal(2 * sqrt(diag(vcov(out))), out$std.error, tolerance = 1e-6, ignore_attr = TRUE)
  }

  skip_if_not_installed("nlme")
  m <- nlme::gls(mpg ~ wt * hp + qsec + gear, data = d_order)
  out <- ggpredict(m, focal, verbose = FALSE)
  expect_equal(sqrt(diag(vcov(out))), out$std.error, tolerance = 1e-6, ignore_attr = TRUE)
})


test_that("rows of vcov() match subsets of predictions, and predictions in any order", {
  d_unbalanced <- CO2[-(1:5), ]
  m <- lm(uptake ~ conc * Type * Treatment, data = d_unbalanced)
  out <- ggpredict(m, c("Type", "Treatment", "conc [235,635]"))
  for (i in list(out[2:5, ], out[order(-out$predicted), ], out[out$x == "Quebec", ])) {
    expect_equal(sqrt(diag(vcov(i))), i$std.error, tolerance = 1e-6, ignore_attr = TRUE)
  }
  # predictions are sorted by the third before the second term
  skip_if_not_installed("effects")
  out <- ggeffect(m, c("Type", "Treatment", "conc [235,635]"))
  expect_equal(sqrt(diag(vcov(out))), out$std.error, tolerance = 1e-6, ignore_attr = TRUE)
})


test_that("rows of vcov() are in the order of the predictions, value labels", {
  skip_if_not_installed("haven")
  skip_if_not_installed("sjlabelled")
  data(efc, package = "ggeffects")
  m <- lm(barthtot ~ c12hour * neg_c_7 + c172code, data = efc, na.action = stats::na.omit)
  out <- ggpredict(
    m,
    c("c12hour [20,100]", "neg_c_7 [10,20]", "c172code [3,1]"),
    vcov = stats::vcov(m),
    verbose = FALSE
  )
  expect_true(any(grepl("low level of education", levels(out$facet), fixed = TRUE)))
  expect_equal(sqrt(diag(vcov(out))), out$std.error, tolerance = 1e-6, ignore_attr = TRUE)
})


test_that("vcov() for subsets with value labels, and without a match", {
  data(efc, package = "ggeffects")
  m <- lm(barthtot ~ c12hour * c161sex + c172code + neg_c_7, data = efc, na.action = stats::na.omit)
  out <- ggpredict(m, c("c161sex", "c172code"))
  out <- out[as.character(out$group) != "low level of education", ]
  expect_equal(sqrt(diag(vcov(out))), out$std.error, tolerance = 1e-5, ignore_attr = TRUE)

  # no column for the fourth focal term
  skip_if_not_installed("effects")
  out <- ggeffect(m, c("c12hour [10,20]", "c161sex", "c172code", "neg_c_7 [10,15]"))
  expect_message(
    {
      vcm <- vcov(out)
    },
    regex = "Could not match"
  )
  expect_null(vcm)
})


test_that("aliased coefficients are ignored for standard errors", {
  data(mtcars)
  mtcars$cyl <- factor(mtcars$cyl)
  mtcars$wt2 <- 2 * mtcars$wt
  m1 <- lm(mpg ~ wt + wt2 + cyl, data = mtcars)
  out <- ggpredict(m1, "cyl", vcov = stats::vcov(m1), verbose = FALSE)
  m2 <- lm(mpg ~ wt + cyl, data = mtcars)
  expect_equal(out$std.error, ggpredict(m2, "cyl")$std.error, tolerance = 1e-6)

  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  m1 <- suppressWarnings(ordinal::clm(rating ~ temp * contact + I(2 * as.numeric(contact)), data = wine))
  m2 <- ordinal::clm(rating ~ temp * contact, data = wine)
  out1 <- suppressWarnings(ggpredict(m1, "contact", verbose = FALSE))
  out2 <- ggpredict(m2, "contact", verbose = FALSE)
  expect_equal(vcov(out1), vcov(out2), tolerance = 1e-4, ignore_attr = TRUE)
})


test_that("standard errors use the contrasts and levels of the fitted model", {
  set.seed(123)
  n <- 300
  contrast_data <- data.frame(
    f = factor(sample(c("a", "b", "c"), n, replace = TRUE, prob = c(0.2, 0.5, 0.3))),
    num = sample(c(1, 2, 7), n, replace = TRUE, prob = c(0.2, 0.5, 0.3)),
    group = factor(rep_len(1:30, n))
  )
  contrast_data$y <- (contrast_data$f == "b") + rnorm(n)
  contrast_data$count <- rpois(n, exp(0.2 + 0.3 * (contrast_data$f == "b"))) * rbinom(n, 1, 0.7)
  contrast_data$prop <- stats::plogis(contrast_data$y / 2)

  # default contrasts are only changed to fit the models
  old_options <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old_options))
  fits <- list(lm = lm(y ~ f + factor(num), data = contrast_data))
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits$lmer <- suppressMessages(lme4::lmer(y ~ f + factor(num) + (1 | group), data = contrast_data))
  }
  if (requireNamespace("glmmTMB", quietly = TRUE)) {
    # predict() needs the contrasts in the call
    fits$glmmTMB <- glmmTMB::glmmTMB(
      count ~ f + factor(num),
      data = contrast_data,
      family = poisson(),
      contrasts = list(f = "contr.sum", `factor(num)` = "contr.sum")
    )
  }
  if (requireNamespace("nlme", quietly = TRUE)) {
    fits$gls <- nlme::gls(y ~ f + factor(num), data = contrast_data)
    # predict() needs all levels of terms like factor(num)
    fits$lme <- nlme::lme(y ~ f, random = ~ 1 | group, data = contrast_data)
  }
  if (requireNamespace("betareg", quietly = TRUE)) {
    fits$betareg <- betareg::betareg(prop ~ f + factor(num), data = contrast_data)
  }
  if (requireNamespace("pscl", quietly = TRUE)) {
    fits$zeroinfl <- pscl::zeroinfl(count ~ f + factor(num) | 1, data = contrast_data)
    fits$hurdle <- pscl::hurdle(count ~ f + factor(num) | 1, data = contrast_data)
  }
  if (requireNamespace("VGAM", quietly = TRUE)) {
    fits$vglm <- VGAM::vglm(count ~ f + factor(num), data = contrast_data, family = VGAM::poissonff())
  }
  options(old_options)

  # columns of the model matrix: intercept, contrasts for levels "c" and "b", contrasts for 2
  sum_contrasts <- stats::contr.sum(3)
  mm <- cbind(1, sum_contrasts[3:2, ], sum_contrasts[c(2, 2), ])
  for (i in names(fits)) {
    vcm <- insight::get_varcov(fits[[i]], component = "conditional")
    expected <- mm[, seq_len(ncol(vcm))] %*% vcm %*% t(mm[, seq_len(ncol(vcm))])
    out <- ggpredict(
      fits[[i]],
      "f [c,b]",
      condition = if (i != "lme") c(num = 2),
      vcov = if (i == "lm") vcm,
      verbose = FALSE
    )
    expect_identical(as.character(out$x), c("c", "b"))
    expect_equal(vcov(out), expected, tolerance = 1e-5, ignore_attr = TRUE, info = i)
    # only confidence intervals are returned for "vglm"
    if (i != "vglm") {
      expect_equal(out$std.error, sqrt(diag(expected)), tolerance = 1e-5, ignore_attr = TRUE, info = i)
    }
  }

  # models without saved contrasts
  skip_if_not_installed("logistf")
  contrast_data$ord <- factor(contrast_data$f, levels = c("c", "a", "b"), ordered = TRUE)
  contrast_data$binary <- as.numeric(contrast_data$y > 0)
  m <- logistf::logistf(binary ~ ord, data = contrast_data)
  out <- ggpredict(m, "ord", verbose = FALSE)
  mm <- cbind(1, stats::contr.poly(3))
  expect_equal(vcov(out), mm %*% vcov(m) %*% t(mm), tolerance = 1e-5, ignore_attr = TRUE)
})


test_that("standard errors use the basis of terms like scale() and poly()", {
  set.seed(123)
  n <- 300
  basis_data <- data.frame(z = rnorm(n), w = rnorm(n), offs = runif(n, 1, 3))
  basis_data$x <- 5 + basis_data$z + rnorm(n)
  basis_data$y <- 0.3 * basis_data$x + basis_data$w + rnorm(n)
  basis_data$count <- rpois(n, exp(0.1 * basis_data$x))
  xz <- stats::poly(basis_data$x, 2)

  skip_if_not_installed("pscl")
  basis_data$zero <- basis_data$count * rbinom(n, 1, 0.7)
  m <- pscl::hurdle(zero ~ 0 + poly(x, 2) * z + offset(log(offs)) | 1, data = basis_data)
  out <- ggpredict(m, "x [4,6]", condition = c(z = 1), verbose = FALSE)
  mm <- cbind(stats::predict(xz, c(4, 6)), 1, stats::predict(xz, c(4, 6)))
  vcm <- vcov(m, model = "count")
  expect_equal(out$std.error, sqrt(rowSums((mm %*% vcm) * mm)), tolerance = 1e-5, ignore_attr = TRUE)

  skip_if_not_installed("VGAM")
  m <- VGAM::vgam(count ~ scale(x), data = basis_data, family = VGAM::poissonff())
  out <- suppressWarnings(ggpredict(m, "x [4,6]", verbose = FALSE))
  reference <- glm(count ~ scale(x), data = basis_data, family = poisson())
  expected <- stats::predict(reference, data.frame(x = c(4, 6)), se.fit = TRUE)$se.fit
  expect_equal(out$std.error, expected, tolerance = 1e-4, ignore_attr = TRUE)

  skip_if_not_installed("AER")
  m <- AER::ivreg(y ~ w + scale(x) | z + scale(x), data = basis_data)
  out <- ggpredict(m, "x [4,6]", verbose = FALSE)
  mm <- cbind(1, mean(basis_data$w), (c(4, 6) - mean(basis_data$x)) / stats::sd(basis_data$x))
  expect_equal(out$std.error, sqrt(rowSums((mm %*% vcov(m)) * mm)), tolerance = 1e-5, ignore_attr = TRUE)
})


skip_if_not_installed("marginaleffects")

test_that("ggaverage, CI based on robust SE", {
  data(iris)
  fit <- lm(Sepal.Length ~ Species, data = iris)
  out <- predict_response(fit, terms = "Species", margin = "average")
  expect_equal(out$conf.low, c(4.86213, 5.79213, 6.44413), tolerance = 1e-4)
  out <- predict_response(fit, terms = "Species", vcov = "HC1", margin = "average")
  expect_equal(out$conf.low, c(4.90749, 5.79174, 6.41028), tolerance = 1e-4)
  out <- ggaverage(fit, terms = "Species", vcov = "HC1")
  expect_equal(out$conf.low, c(4.90749, 5.79174, 6.41028), tolerance = 1e-4)
})
