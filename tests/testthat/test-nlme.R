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

test_that("ggpredict, nlme returns delta-method confidence intervals", {
  data(Loblolly)
  m <- nlme::nlme(
    height ~ SSasymp(age, Asym, R0, lrc),
    data = Loblolly,
    fixed = Asym + R0 + lrc ~ 1,
    random = Asym ~ 1,
    start = c(Asym = 103, R0 = -8.5, lrc = -3.3)
  )
  out <- ggpredict(m, "age [5, 15, 25]")
  # reference: closed-form value and gradient of f = Asym + (R0 - Asym) * exp(-exp(lrc) * x)
  b <- nlme::fixef(m)
  x <- c(5, 15, 25)
  e <- exp(-exp(b[["lrc"]]) * x)
  ref <- b[["Asym"]] + (b[["R0"]] - b[["Asym"]]) * e
  grad <- cbind(1 - e, e, (b[["R0"]] - b[["Asym"]]) * e * (-x * exp(b[["lrc"]])))
  ref_se <- sqrt(rowSums((grad %*% stats::vcov(m)) * grad))
  tcrit <- stats::qt(0.975, df = insight::get_df(m, type = "wald")[1])
  expect_equal(out$predicted, as.vector(ref), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$std.error, ref_se, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.low, as.vector(ref) - tcrit * ref_se, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.high, as.vector(ref) + tcrit * ref_se, tolerance = 1e-4, ignore_attr = TRUE)
})
