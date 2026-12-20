skip_on_os(c("mac", "solaris"))
skip_if_not_installed("lme4")
skip_if_not_installed("nlme")

test_that("ggpredict, lme", {
  skip_if_not_installed("effects")
  data(Orthodont, package = "nlme")
  fit <- nlme::lme(distance ~ age + Sex, data = Orthodont, random = ~ 1 | Subject)
  expect_s3_class(ggpredict(fit, "age"), "data.frame")
  expect_s3_class(ggpredict(fit, c("age", "Sex")), "data.frame")
  expect_s3_class(ggpredict(fit, "age", type = "random", verbose = FALSE), "data.frame")
  expect_s3_class(ggpredict(fit, c("age", "Sex"), type = "random", verbose = FALSE), "data.frame")
  expect_s3_class(ggeffect(fit, "age"), "data.frame")
  expect_s3_class(ggeffect(fit, c("age", "Sex")), "data.frame")
})

test_that("ggpredict, lme", {
  data(Orthodont, package = "nlme")
  m5 <- lme4::lmer(distance ~ age * Sex + (age | Subject), data = Orthodont)
  m6 <- nlme::lme(distance ~ age * Sex, data = Orthodont, random = ~ age | Subject)
  expect_s3_class(ggpredict(m5, c("age", "Sex")), "data.frame")
  expect_s3_class(ggpredict(m6, c("age", "Sex")), "data.frame")
  expect_s3_class(ggpredict(m5, c("age", "Sex"), type = "random", verbose = FALSE), "data.frame")
  expect_s3_class(ggpredict(m6, c("age", "Sex"), type = "random", verbose = FALSE), "data.frame")
})

test_that("ggpredict, lme, type=re", {
  data(sleepstudy, package = "lme4")
  m7 <- nlme::lme(Reaction ~ Days, random = ~ Days | Subject, sleepstudy, method = "REML")
  out1 <- ggpredict(m7, "Days", interval = "confidence")
  out2 <- ggpredict(m7, "Days", interval = "prediction")
  expect_equal(
    out1$predicted,
    c(
      251.4051, 261.87239, 272.33968, 282.80696, 293.27425, 303.74153,
      314.20882, 324.67611, 335.14339, 345.61068
    ),
    tolerance = 1e-3
  )
  expect_equal(
    out1$conf.low,
    c(
      237.928, 248.46965, 258.32998, 267.5903, 276.37872, 284.82043,
      293.01462, 301.03256, 308.92359, 316.72167
    ),
    tolerance = 1e-3
  )
  expect_equal(
    out2$predicted,
    c(
      251.4051, 261.87239, 272.33968, 282.80696, 293.27425, 303.74153,
      314.20882, 324.67611, 335.14339, 345.61068
    ),
    tolerance = 1e-3
  )
  expect_equal(
    out2$conf.low,
    c(
      199.10003, 209.58643, 219.89485, 230.0269, 239.98591, 249.77677,
      259.4057, 268.88, 278.20776, 287.39759
    ),
    tolerance = 1e-3
  )
})

test_that("ggpredict, lme with character predictor", {
  d <- nlme::Orthodont
  d$sex_chr <- as.character(d$Sex)
  # factor with the same levels (and reference level) as the character vector
  d$sex_fct <- factor(d$sex_chr)
  m_chr <- nlme::lme(distance ~ age + sex_chr, data = d, random = ~ 1 | Subject)
  m_fct <- nlme::lme(distance ~ age + sex_fct, data = d, random = ~ 1 | Subject)
  out <- ggpredict(m_chr, "age", condition = c(sex_chr = "Male"))
  ref <- ggpredict(m_fct, "age", condition = c(sex_fct = "Male"))
  expect_equal(out$predicted, ref$predicted, tolerance = 1e-4)
  expect_equal(out$conf.low, ref$conf.low, tolerance = 1e-4)
  expect_false(anyNA(ggpredict(m_chr, "age")$predicted))
  # data-dependent bases, e.g. of poly(), are taken from the model
  m_chr <- nlme::lme(distance ~ poly(age, 2) + sex_chr, data = d, random = ~ 1 | Subject)
  m_fct <- nlme::lme(distance ~ poly(age, 2) + sex_fct, data = d, random = ~ 1 | Subject)
  out <- ggpredict(m_chr, "age [8, 10, 14]", condition = c(sex_chr = "Male"), verbose = FALSE)
  ref <- ggpredict(m_fct, "age [8, 10, 14]", condition = c(sex_fct = "Male"), verbose = FALSE)
  expect_equal(out$predicted, ref$predicted, tolerance = 1e-4)
})

test_that("ggpredict, lme, type=random with grouping factor as focal term", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m_lme <- nlme::lme(Reaction ~ Days, random = ~ Days | Subject, data = sleepstudy)
  m_lmer <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
  out_lme <- ggpredict(m_lme, c("Days", "Subject"), type = "random", verbose = FALSE)
  out_lmer <- ggpredict(m_lmer, c("Days", "Subject"), type = "random", verbose = FALSE)
  expect_equal(out_lme$predicted, out_lmer$predicted, tolerance = 1e-4)
  expect_equal(out_lme$conf.low, out_lmer$conf.low, tolerance = 1e-3)
  expect_equal(out_lme$conf.high, out_lmer$conf.high, tolerance = 1e-3)
  expect_gt(stats::sd(out_lme$predicted[out_lme$x == 0]), 1)
  # population-level predictions are unchanged
  fixed <- ggpredict(m_lme, "Days", verbose = FALSE)
  expect_equal(
    fixed$predicted,
    as.vector(stats::predict(m_lme, newdata = data.frame(Days = fixed$x), level = 0)),
    tolerance = 1e-4
  )
  random_other <- ggpredict(m_lme, "Days", type = "random", verbose = FALSE)
  expect_equal(random_other$predicted, fixed$predicted, tolerance = 1e-8)
})

test_that("ggpredict, lme, type=random, numeric grouping variable", {
  skip_if_not_installed("lme4")
  d <- as.data.frame(nlme::Orthodont)
  d$id <- as.integer(d$Subject)
  m_lme <- nlme::lme(distance ~ age, random = ~ 1 | id, data = d)
  m_lmer <- lme4::lmer(distance ~ age + (1 | id), data = d)
  out_lme <- ggpredict(m_lme, c("age", "id"), type = "random", verbose = FALSE)
  out_lmer <- ggpredict(m_lmer, c("age", "id"), type = "random", verbose = FALSE)
  # representative values that are not groups of the model: population level
  expect_false(anyNA(out_lme$predicted))
  expect_equal(out_lme$predicted, out_lmer$predicted, tolerance = 1e-4)
})

test_that("ggpredict, lme, type=random, character predictor", {
  d <- as.data.frame(nlme::Orthodont)
  d$sex_chr <- as.character(d$Sex)
  m <- nlme::lme(distance ~ age + sex_chr, random = ~ 1 | Subject, data = d)
  out <- ggpredict(m, c("age", "Subject [M01, M02]"), type = "random", verbose = FALSE)
  expect_false(anyNA(out$predicted))
  expect_gt(length(unique(out$predicted[out$x == 8])), 1)
  # group-specific minus population level equals the random intercept
  fixed <- ggpredict(m, "age [8]", verbose = FALSE)
  ref <- nlme::ranef(m)["M01", 1]
  expect_equal(out$predicted[out$x == 8 & out$group == "M01"] - fixed$predicted, ref, tolerance = 1e-4)
})

test_that("ggpredict, glmmPQL, type=random with grouping factor as focal term", {
  skip_if_not_installed("MASS")
  data(bacteria, package = "MASS")
  m <- suppressMessages(MASS::glmmPQL(
    y ~ trt, random = ~ 1 | ID, family = binomial, data = bacteria, verbose = FALSE
  ))
  out <- ggpredict(m, c("trt", "ID [X01, X02, X03]"), type = "random", verbose = FALSE)
  expect_false(anyNA(out$predicted))
  expect_gt(length(unique(out$predicted[out$x == "placebo"])), 1)
  fixed <- ggpredict(m, "trt", verbose = FALSE)
  expect_equal(
    fixed$predicted,
    as.vector(stats::plogis(stats::predict(m, newdata = data.frame(trt = fixed$x), level = 0))),
    tolerance = 1e-4
  )
})

test_that("ggpredict, lme, type=random with condition on grouping factor", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m_lme <- nlme::lme(Reaction ~ Days, random = ~ Days | Subject, data = sleepstudy)
  m_lmer <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
  out_lme <- ggpredict(m_lme, "Days", type = "random", condition = c(Subject = "308"), verbose = FALSE)
  out_lmer <- ggpredict(m_lmer, "Days", type = "random", condition = c(Subject = "308"), verbose = FALSE)
  expect_equal(out_lme$predicted, out_lmer$predicted, tolerance = 1e-3)
  # type = "fixed" ignores the condition for predictions
  fixed <- ggpredict(m_lme, "Days", condition = c(Subject = "308"), verbose = FALSE)
  expect_equal(
    fixed$predicted,
    as.vector(stats::predict(m_lme, newdata = data.frame(Days = fixed$x), level = 0)),
    tolerance = 1e-4
  )
})

test_that("ggpredict, nlme, type=random with grouping factor as focal term", {
  d <- as.data.frame(datasets::Loblolly)
  m <- nlme::nlme(
    height ~ SSasymp(age, Asym, R0, lrc), data = d, fixed = Asym + R0 + lrc ~ 1,
    random = Asym ~ 1 | Seed, start = c(Asym = 103, R0 = -8.5, lrc = -3.3)
  )
  # insight cannot recover the data of nlme models ("Could not get model data")
  out <- suppressWarnings(ggpredict(m, c("age", "Seed [301, 303]"), type = "random", verbose = FALSE))
  nd <- data.frame(age = out$x, Seed = factor(as.character(out$group), levels = levels(d$Seed)))
  expect_equal(out$predicted, as.vector(stats::predict(m, newdata = nd, level = 1)), tolerance = 1e-6)
})
