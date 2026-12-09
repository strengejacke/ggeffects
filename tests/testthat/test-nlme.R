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

test_that("ggpredict, lme, random effect as focal term with nested random effects", {
  # https://github.com/strengejacke/sjPlot/issues/899
  mydata <- structure(list(id = c("F530", "F530", "F530", "F530", "F530", "M391", "M391", "M391", "M391", "M391", "M391", "M391"),testforid = structure(c(1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 2L, 2L, 2L), levels = c("1", "2"), class = c("ordered", "factor")), time = c(12.043, 60.308, 156.439, 900.427, 1844.542, 42.095, 61.028, 130.627, 194.893, 238.893, 905.282, 1859.534), a = c(35.5786398928957, 35.4973671656257, 36.7414694383557, 37.4316029157078, 36.0805603474457, 38.892219234833, 37.081136308003, 37.339272893363, 36.744902161663, 36.741897283613, 38.158072893363, 38.946697283613), b = c(0.0079975108148372, 0.0151689857479705, 0.0275942757878888, 0.0125676102827941, 0.0352227834243443, 0.0195902976534779, 0.0118588484445401, 0.0069799148425349, 0.00723445099500534, 0.00787758751826021, 0.0162518412492866, 0.0127526068249484), c = c(1, 0, 0, 0, 1, 0, 1, 0, 0, 1, 0, 0)), row.names = 1:12, class = "data.frame")
  m <- nlme::lme(
    a ~ b + c,
    random = list(id = ~1, testforid = ~1),
    correlation = nlme::corExp(metric = "maximum", nugget = TRUE),
    method = "ML",
    data = mydata
  )
  out <- ggpredict(m, c("b", "id"), type = "random", verbose = FALSE)
  expect_identical(sort(unique(as.character(out$group))), c("F530", "M391"))
  expect_false(anyNA(out$predicted))
})
