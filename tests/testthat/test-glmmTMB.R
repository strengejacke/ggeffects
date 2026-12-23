skip_on_cran()
skip_on_os(c("mac", "solaris"))

skip_if_not_installed("glmmTMB")
skip_if_not_installed("marginaleffects")
skip_if_not_installed("lme4")
skip_if_not_installed("emmeans")
skip_if_not_installed("withr")

withr::with_options(
  list(ggeffects_warning_bias_correction = FALSE),
  test_that("validate ggpredict against predict, nbinom", {
    data(Owls, package = "glmmTMB")
    data(Salamanders, package = "glmmTMB")
    m1 <- suppressWarnings(glmmTMB::glmmTMB(
      SiblingNegotiation ~ SexParent + ArrivalTime + (1 | Nest),
      data = Owls,
      family = glmmTMB::nbinom1()
    ))
    m2 <- glmmTMB::glmmTMB(
      SiblingNegotiation ~ SexParent + ArrivalTime + (1 | Nest),
      data = Owls,
      family = glmmTMB::nbinom2()
    )
    m4 <- glmmTMB::glmmTMB(
      SiblingNegotiation ~ FoodTreatment + ArrivalTime + SexParent + (1 | Nest),
      data = Owls,
      ziformula = ~1,
      family = glmmTMB::truncated_poisson(link = "log")
    )
    nd <- data_grid(m1, "SexParent")
    pr <- predict(m1, newdata = nd, type = "link", se.fit = TRUE)
    linv <- insight::link_inverse(m1)
    dof <- insight::get_df(m1, type = "wald", verbose = FALSE)
    tcrit <- stats::qt(0.975, df = dof)

    out1 <- data.frame(
      predicted = linv(pr$fit),
      conf.low = linv(pr$fit - tcrit * pr$se.fit),
      conf.high = linv(pr$fit + tcrit * pr$se.fit)
    )
    out2 <- ggpredict(m1, "SexParent")

    expect_equal(
      out1$predicted,
      out2$predicted,
      tolerance = 1e-4,
      ignore_attr = TRUE
    )
    expect_equal(
      out1$conf.low,
      out2$conf.low,
      tolerance = 1e-4,
      ignore_attr = TRUE
    )
    expect_equal(
      out1$conf.high,
      out2$conf.high,
      tolerance = 1e-4,
      ignore_attr = TRUE
    )

    expect_s3_class(ggpredict(m1, c("ArrivalTime", "SexParent")), "data.frame")
    expect_s3_class(ggpredict(m2, c("ArrivalTime", "SexParent")), "data.frame")
    expect_s3_class(
      ggpredict(m4, c("FoodTreatment", "ArrivalTime [21,24,30]", "SexParent")),
      "data.frame"
    ) # nolint
    expect_s3_class(
      ggpredict(
        m1,
        c("ArrivalTime", "SexParent"),
        type = "random",
        verbose = FALSE
      ),
      "data.frame"
    )
    expect_s3_class(
      ggpredict(
        m4,
        c("FoodTreatment", "ArrivalTime [21,24,30]", "SexParent"),
        type = "random",
        verbose = FALSE
      ), # nolint
      "data.frame"
    )

    expect_message(ggpredict(
      m1,
      c("ArrivalTime", "SexParent"),
      type = "zero_inflated"
    ))

    # p1 <- ggpredict(m1, c("ArrivalTime", "SexParent"))
    # p2 <- ggpredict(m2, c("ArrivalTime", "SexParent"))
    # p3 <- ggemmeans(m1, c("ArrivalTime", "SexParent"))
    # p4 <- ggemmeans(m2, c("ArrivalTime", "SexParent"))
    # expect_equal(p1$predicted[1], p3$predicted[1], tolerance = 1e-3)
    # expect_equal(p2$predicted[1], p4$predicted[1], tolerance = 1e-3)

    # # test messages for unit- and population level predictions
    # expect_message(
    #   predict_response(m1, "Nest"),
    #   regex = "All focal terms are included"
    # )
    # expect_message(
    #   predict_response(m1, "SexParent", type = "random"),
    #   regex = "It seems that unit-level predictions"
    # )
  })
)


withr::with_options(
  list(ggeffects_warning_bias_correction = FALSE),
  test_that("validate ggpredict lmer against marginaleffects", {
    data(Owls, package = "glmmTMB")
    m1 <- suppressWarnings(glmmTMB::glmmTMB(
      SiblingNegotiation ~ SexParent + ArrivalTime + (1 | Nest),
      data = Owls,
      family = glmmTMB::nbinom1()
    ))
    out1 <- suppressWarnings(marginaleffects::predictions(
      m1,
      variables = "SexParent",
      newdata = marginaleffects::datagrid(m1),
      vcov = FALSE,
      re.form = NULL
    ))
    out1 <- out1[order(out1$SexParent), ]
    out2 <- ggpredict(
      m1,
      "SexParent",
      condition = c(Nest = "Oleyes"),
      type = "random",
      verbose = FALSE
    )
    expect_equal(
      out1$estimate,
      out2$predicted,
      tolerance = 1e-4,
      ignore_attr = TRUE
    )
  })
)


data(Salamanders, package = "glmmTMB")

m3 <- glmmTMB::glmmTMB(
  count ~ spp + mined + (1 | site),
  ziformula = ~ spp + mined,
  family = glmmTMB::truncated_poisson(),
  data = Salamanders
)
m4 <- glmmTMB::glmmTMB(
  count ~ spp + mined + (1 | site),
  ziformula = ~ spp + mined + (1 | site),
  family = glmmTMB::truncated_poisson(),
  data = Salamanders
)
m5 <- glmmTMB::glmmTMB(
  count ~ spp + mined + cover + (1 | site),
  ziformula = ~ spp + mined,
  family = glmmTMB::truncated_poisson(),
  data = Salamanders
)

test_that("ggpredict, glmmTMB 1", {
  p1 <- ggpredict(m3, "mined", type = "fixed", verbose = FALSE)
  p2 <- ggpredict(m3, "mined", type = "zero_inflated", verbose = FALSE)
  p3 <- ggpredict(m3, "mined", interval = "prediction", verbose = FALSE)
  p4 <- ggpredict(
    m3,
    "mined",
    type = "zero_inflated",
    interval = "prediction",
    verbose = FALSE
  )
  expect_gt(p3$conf.high[1], p1$conf.high[1])
  expect_gt(p4$conf.high[1], p2$conf.high[1])
  expect_s3_class(
    ggpredict(m3, "mined", type = "zero_inflated", verbose = FALSE),
    "data.frame"
  )
})


test_that("ggpredict and ggaverage, glmmTMB", {
  data(Salamanders, package = "glmmTMB")
  mx <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~mined,
    family = poisson(),
    data = Salamanders
  )
  # make sure that "type" arguments return the same results
  p1 <- ggpredict(mx, "mined", verbose = FALSE)
  p2 <- ggaverage(mx, "mined", verbose = FALSE)
  expect_equal(p1$predicted, p2$predicted, tolerance = 0.1)

  p1 <- ggpredict(mx, "mined", type = "fixed", verbose = FALSE)
  p2 <- ggaverage(mx, "mined", type = "fixed", verbose = FALSE)
  expect_equal(p1$predicted, p2$predicted, tolerance = 0.1)

  p1 <- ggpredict(mx, "mined", type = "zero_inflated", verbose = FALSE)
  p2 <- ggaverage(mx, "mined", type = "zero_inflated", verbose = FALSE)
  expect_equal(p1$predicted, p2$predicted, tolerance = 0.1)

  p1 <- ggpredict(mx, "mined", type = "zi_prob", verbose = FALSE)
  p2 <- ggaverage(mx, "mined", type = "zi_prob", verbose = FALSE)
  expect_equal(p1$predicted, p2$predicted, tolerance = 0.1)
})

test_that("ggpredict, glmmTMB 4", {
  skip_on_os("linux")
  set.seed(123)
  out <- ggemmeans(m3, "mined", type = "zero_inflated", verbose = FALSE)
  expect_equal(out$conf.low, c(0.07499, 1.48699), tolerance = 1e-1)
  set.seed(123)
  out1 <- ggpredict(m3, "mined", type = "simulate", verbose = FALSE)
  out2 <- ggaverage(m3, "mined", type = "response", verbose = FALSE)
  expect_equal(out1$predicted, out2$predicted, tolerance = 1e-2)
})

test_that("ggpredict, glmmTMB 5", {
  p1 <- ggpredict(m4, "mined", type = "fixed", verbose = FALSE)
  p2 <- ggpredict(m4, "mined", type = "zero_inflated", verbose = FALSE)
  p3 <- ggpredict(m4, "mined", interval = "prediction", verbose = FALSE)
  p4 <- ggpredict(
    m4,
    "mined",
    type = "zero_inflated",
    interval = "prediction",
    verbose = FALSE
  )
  expect_gt(p3$conf.high[1], p1$conf.high[1])
  expect_gt(p4$conf.high[1], p2$conf.high[1])

  p1 <- ggpredict(m4, c("spp", "mined"), type = "fixed", verbose = FALSE)
  p2 <- ggpredict(
    m4,
    c("spp", "mined"),
    type = "zero_inflated",
    verbose = FALSE
  )
  p3 <- ggpredict(
    m4,
    c("spp", "mined"),
    interval = "prediction",
    verbose = FALSE
  )
  p4 <- ggpredict(
    m4,
    c("spp", "mined"),
    type = "zero_inflated",
    interval = "prediction",
    verbose = FALSE
  )
  expect_gt(p3$conf.high[1], p1$conf.high[1])
  expect_gt(p4$conf.high[1], p2$conf.high[1])
})


test_that("ggpredict, glmmTMB 6", {
  p <- ggpredict(m3, "spp", type = "zero_inflated", verbose = FALSE)
  expect_true(all(p$conf.low > 0))
  set.seed(100)
  p <- ggpredict(m3, "spp", type = "zero_inflated", verbose = FALSE)
  expect_true(all(p$conf.low > 0))
})


test_that("ggpredict, glmmTMB-simulate", {
  expect_s3_class(ggpredict(m3, "mined", type = "simulate"), "data.frame")
  expect_s3_class(
    ggpredict(m3, c("spp", "mined"), type = "simulate"),
    "data.frame"
  )
  expect_s3_class(ggpredict(m4, "mined", type = "simulate"), "data.frame")
  expect_s3_class(
    ggpredict(m4, c("spp", "mined"), type = "simulate"),
    "data.frame"
  )
})


test_that("ggpredict, glmmTMB 7", {
  data(Salamanders, package = "glmmTMB")
  md <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~ spp + mined,
    dispformula = ~DOY,
    family = glmmTMB::truncated_poisson(),
    data = Salamanders
  )
  p1 <- ggpredict(md, c("spp", "mined"), type = "fixed", verbose = FALSE)
  p2 <- ggpredict(
    md,
    c("spp", "mined"),
    type = "zero_inflated",
    verbose = FALSE
  )
  p3 <- suppressWarnings(ggpredict(
    md,
    c("spp", "mined"),
    interval = "prediction",
    verbose = FALSE
  ))
  p4 <- suppressWarnings(ggpredict(
    md,
    c("spp", "mined"),
    interval = "prediction",
    verbose = FALSE
  ))
  expect_gt(p3$conf.high[1], p1$conf.high[1])
  expect_gt(p4$conf.high[1], p2$conf.high[1])
})


test_that("ggpredict, glmmTMB 8", {
  data(efc_test)
  m5 <- glmmTMB::glmmTMB(
    negc7d ~ c12hour + e42dep + c161sex + c172code + (1 | grp),
    data = efc_test,
    ziformula = ~c172code,
    family = binomial(link = "logit")
  )
  expect_s3_class(
    ggpredict(m5, "c161sex", type = "fixed", verbose = FALSE),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m5, "c161sex", type = "zero_inflated", verbose = FALSE),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m5, "c161sex", type = "random", verbose = FALSE),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m5, "c161sex", type = "zero_inflated_random", verbose = FALSE),
    "data.frame"
  )
})


test_that("validate ggpredict against predict, binomial", {
  data(efc_test)
  m6 <- glmmTMB::glmmTMB(
    negc7d ~ c12hour + e42dep + c161sex + c172code + (1 | grp),
    data = efc_test,
    family = binomial(link = "logit")
  )
  expect_s3_class(
    ggpredict(m6, "c161sex", type = "fixed", verbose = FALSE),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m6, "c161sex", type = "random", verbose = FALSE),
    "data.frame"
  )

  nd <- data_grid(m6, "e42dep")
  pr <- predict(m6, newdata = nd, type = "link", se.fit = TRUE)
  linv <- insight::link_inverse(m6)
  dof <- insight::get_df(m6, type = "wald", verbose = FALSE)
  tcrit <- stats::qt(0.975, df = dof)
  out1 <- data.frame(
    predicted = linv(pr$fit),
    conf.low = linv(pr$fit - tcrit * pr$se.fit),
    conf.high = linv(pr$fit + tcrit * pr$se.fit)
  )
  out2 <- ggpredict(m6, "e42dep")

  expect_equal(
    out1$predicted,
    out2$predicted,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$conf.low,
    out2$conf.low,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$conf.high,
    out2$conf.high,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})


test_that("ggpredict, glmmTMB", {
  data(efc_test)
  efc_test$tot_sc_e <- as.numeric(efc_test$tot_sc_e)
  efc_test$c172code <- as.factor(efc_test$c172code)
  m7 <- glmmTMB::glmmTMB(
    tot_sc_e ~ neg_c_7 * c172code + c161sex + (1 | grp),
    data = efc_test,
    ziformula = ~c172code,
    family = glmmTMB::nbinom1()
  )
  expect_s3_class(ggpredict(m7, "neg_c_7"), "data.frame")
  expect_s3_class(ggpredict(m7, "neg_c_7 [all]"), "data.frame")
  expect_s3_class(
    ggpredict(m7, "neg_c_7", type = "zero_inflated"),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m7, "neg_c_7 [all]", type = "zero_inflated"),
    "data.frame"
  )

  expect_s3_class(ggpredict(m7, c("neg_c_7", "c172code")), "data.frame")
  expect_s3_class(ggpredict(m7, c("neg_c_7 [all]", "c172code")), "data.frame")
  expect_s3_class(
    ggpredict(m7, c("neg_c_7", "c172code"), type = "zero_inflated"),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m7, c("neg_c_7 [all]", "c172code"), type = "zero_inflated"),
    "data.frame"
  )
})


test_that("ggpredict, glmmTMB", {
  data(efc_test)
  efc_test$tot_sc_e <- as.numeric(efc_test$tot_sc_e)
  efc_test$c172code <- as.factor(efc_test$c172code)
  m8 <- glmmTMB::glmmTMB(
    tot_sc_e ~ neg_c_7 * c172code + (1 | grp),
    data = efc_test,
    ziformula = ~c172code,
    family = glmmTMB::nbinom1()
  )
  expect_s3_class(ggpredict(m8, "neg_c_7"), "data.frame")
  expect_s3_class(ggpredict(m8, "neg_c_7 [all]"), "data.frame")
  expect_s3_class(
    ggpredict(m8, "neg_c_7", type = "zero_inflated"),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m8, "neg_c_7 [all]", type = "zero_inflated"),
    "data.frame"
  )

  expect_s3_class(ggpredict(m8, c("neg_c_7", "c172code")), "data.frame")
  expect_s3_class(ggpredict(m8, c("neg_c_7 [all]", "c172code")), "data.frame")
  expect_s3_class(
    ggpredict(m8, c("neg_c_7", "c172code"), type = "zero_inflated"),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m8, c("neg_c_7 [all]", "c172code"), type = "zero_inflated"),
    "data.frame"
  )

  # test predictoin intervals
  m9 <- glmmTMB::glmmTMB(
    tot_sc_e ~ neg_c_7 + c172code + (1 | grp),
    data = efc_test,
    ziformula = ~c172code,
    family = glmmTMB::nbinom1()
  )
  d <- data_grid(m9, "c172code")
  # count model, confidence intervals
  out <- predict_response(m9, "c172code", verbose = FALSE)
  expect_equal(out$predicted, c(0.7024, 0.98046, 1.30764), tolerance = 1e-4)
  expect_equal(out$conf.high, c(0.92549, 1.21318, 1.8271), tolerance = 1e-4)
  expect_equal(
    out$predicted,
    predict(m9, newdata = d, re.form = NA, type = "conditional"),
    tolerance = 1e-4
  )
  # count model, prediction intervals
  out <- predict_response(
    m9,
    "c172code",
    interval = "prediction",
    verbose = FALSE
  )
  expect_equal(out$predicted, c(0.7024, 0.98046, 1.30764), tolerance = 1e-4)
  expect_equal(out$conf.high, c(1.66211, 2.27867, 3.15855), tolerance = 1e-4)
  expect_equal(
    out$predicted,
    predict(m9, newdata = d, re.form = NA, type = "conditional"),
    tolerance = 1e-4
  )
  # zero-inflated model, CI
  set.seed(123)
  out <- predict_response(
    m9,
    "c172code",
    type = "zero_inflated",
    verbose = FALSE
  )
  expect_equal(out$predicted, c(0.7024, 0.98046, 1.17279), tolerance = 1e-4)
  expect_equal(out$conf.high, c(1.14341, 1.5738, 1.64859), tolerance = 1e-4)
  # standard errors match the width of the confidence intervals, also if limits are cut at zero
  expect_equal(out$conf.high - out$predicted, stats::qnorm(0.975) * out$std.error, tolerance = 1e-4)
  expect_equal(
    out$predicted,
    predict(m9, newdata = d, re.form = NA, type = "response"),
    tolerance = 1e-4
  )
  # zero-inflated model, PI
  set.seed(123)
  out <- predict_response(
    m9,
    "c172code",
    type = "zero_inflated",
    interval = "prediction"
  )
  expect_equal(out$predicted, c(0.7024, 0.98046, 1.17279), tolerance = 1e-4)
  # uncertainty of the expected value and of the residuals is combined on the log scale
  expect_equal(out$conf.high, c(1.817, 2.518, 2.8387), tolerance = 1e-3)
  expect_equal(
    out$predicted,
    predict(m9, newdata = d, re.form = NA, type = "response"),
    tolerance = 1e-4
  )
})


test_that("ggpredict, glmmTMB", {
  data(Salamanders, package = "glmmTMB")
  m9 <- glmmTMB::glmmTMB(
    count ~ spp + cover + mined + (1 | site),
    ziformula = ~DOY,
    dispformula = ~spp,
    data = Salamanders,
    family = glmmTMB::nbinom2()
  )
  expect_s3_class(
    ggpredict(m9, c("cover", "mined", "spp"), type = "fixed"),
    "data.frame"
  )
  expect_s3_class(
    ggpredict(m9, c("cover", "mined", "spp"), type = "zero_inflated"),
    "data.frame"
  ) # nolint
  expect_s3_class(
    suppressWarnings(ggpredict(
      m9,
      c("cover", "mined", "spp"),
      type = "random",
      verbose = FALSE
    )),
    "data.frame"
  ) # nolint
  expect_s3_class(
    suppressWarnings(ggpredict(
      m9,
      c("cover", "mined", "spp"),
      type = "zero_inflated_random",
      verbose = FALSE
    )),
    "data.frame"
  ) # nolint
})


test_that("validate ggpredict against predict, linear, REML-fit", {
  data(sleepstudy, package = "lme4")
  # REML-fit
  m10 <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 + Days | Subject),
    data = sleepstudy,
    REML = TRUE
  )
  nd <- data_grid(m10, "Days")
  pr <- predict(m10, newdata = nd, type = "link", se.fit = TRUE)
  dof <- insight::get_df(m10, type = "wald", verbose = FALSE)
  tcrit <- stats::qt(0.975, df = dof)
  out1 <- data.frame(
    predicted = pr$fit,
    conf.low = pr$fit - tcrit * pr$se.fit,
    conf.high = pr$fit + tcrit * pr$se.fit
  )
  out2 <- ggpredict(
    m10,
    "Days",
    type = "random",
    interval = "confidence",
    verbose = FALSE
  )

  expect_equal(
    out1$predicted,
    out2$predicted,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$conf.low,
    out2$conf.low,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$conf.high,
    out2$conf.high,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  # ML-fit
  m11 <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 + Days | Subject),
    data = sleepstudy,
    REML = FALSE
  )
  nd <- data_grid(m11, "Days")
  pr <- predict(m11, newdata = nd, type = "link", se.fit = TRUE)
  dof <- insight::get_df(m11, type = "wald", verbose = FALSE)
  tcrit <- stats::qt(0.975, df = dof)
  out1 <- data.frame(
    predicted = pr$fit,
    conf.low = pr$fit - tcrit * pr$se.fit,
    conf.high = pr$fit + tcrit * pr$se.fit
  )
  out2 <- ggpredict(m11, "Days")
  out3 <- ggpredict(
    m11,
    "Days",
    type = "random",
    interval = "confidence",
    verbose = FALSE
  )

  expect_equal(
    out1$predicted,
    out2$predicted,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$predicted,
    out3$predicted,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$conf.low,
    out2$conf.low,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$conf.low,
    out3$conf.low,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$conf.high,
    out2$conf.high,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    out1$conf.high,
    out3$conf.high,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})


test_that("glmmTMB, validate all functions against predict", {
  data(Salamanders, package = "glmmTMB")
  m <- glmmTMB::glmmTMB(
    count ~ spp + (1 | site),
    ziformula = ~spp,
    family = glmmTMB::truncated_poisson(),
    data = Salamanders
  )
  nd <- new_data(m, "spp")

  out1 <- exp(predict(m, newdata = nd, type = "link"))
  out2 <- ggpredict(m, "spp", type = "fixed")
  out3 <- ggaverage(m, "spp", type = "conditional")
  out4 <- suppressWarnings(marginaleffects::avg_predictions(
    m,
    variables = "spp",
    type = "conditional",
    re.form = NULL
  ))

  expect_equal(out1, out2$predicted, tolerance = 1e-3, ignore_attr = TRUE)
  expect_equal(
    out3$predicted,
    out4$estimate,
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
  expect_equal(
    out3$predicted,
    c(2.36678, 1.70466, 2.7653, 2.05614, 3.94502, 3.74413, 2.38322),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )

  out1 <- predict(m, newdata = nd, type = "response")
  out2 <- ggpredict(m, "spp", type = "zero_inflated")
  out3 <- ggaverage(m, "spp", type = "zero_inflated")
  out4 <- suppressWarnings(marginaleffects::avg_predictions(
    m,
    variables = "spp",
    re.form = NULL
  ))

  expect_equal(out1, out2$predicted, tolerance = 1e-3, ignore_attr = TRUE)
  expect_equal(
    out3$predicted,
    out4$estimate,
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})


test_that("glmmTMB, orderedbeta", {
  skip_if_not_installed("datawizard")
  data(mtcars)
  mtcars$ord <- datawizard::normalize(mtcars$mpg)
  m <- glmmTMB::glmmTMB(
    ord ~ wt + hp + as.factor(gear) + (1 | cyl),
    data = mtcars,
    family = glmmTMB::ordbeta()
  )
  out1 <- ggpredict(m, "hp [50,80,120,150,250,330]")
  out2 <- ggaverage(m, "hp [50,80,120,150,250,330]")
  expect_snapshot(print(out1))
  expect_snapshot(print(out2))
})


test_that("glmmTMB, orderedbeta", {
  skip_if_not_installed("emmeans")
  mod1 <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~mined,
    family = glmmTMB::nbinom2,
    data = Salamanders
  )
  out1 <- ggemmeans(mod1, c("mined", "spp"), type = "zero_inflated")
  out2 <- ggpredict(mod1, c("mined", "spp"), type = "zero_inflated")
  expect_equal(
    out1$predicted,
    c(
      0.2127,
      0.0539,
      0.2872,
      0.1009,
      0.3675,
      0.4351,
      0.2534,
      1.8883,
      0.4783,
      2.5505,
      0.8956,
      3.2636,
      3.8639,
      2.2505
    ),
    tolerance = 1e-3
  )
  expect_equal(out1$predicted, out2$predicted, tolerance = 1e-3)
})


test_that("glmmTMB, inverse-link", {
  data(warpbreaks)
  set.seed(123)
  warpbreaks$ID <- sample.int(5, nrow(warpbreaks), replace = TRUE)
  m <- suppressWarnings(glmmTMB::glmmTMB(
    breaks ~ wool * tension + (1 | ID),
    family = Gamma(),
    data = warpbreaks
  ))
  out <- predict_response(m, c("wool", "tension"))
  expect_equal(
    out$predicted,
    c(44.63071, 23.98565, 24.60601, 28.16438, 28.58486, 18.80825),
    tolerance = 1e-3
  )
  expect_true(all(out$predicted > out$conf.low))
})

test_that("ggpredict, glmmTMB, zero-inflated CI with factor in condition", {
  out <- ggpredict(
    m5,
    "mined",
    type = "zero_inflated",
    condition = c(spp = "GP"),
    verbose = FALSE
  )
  expect_false(anyNA(out$conf.low))
  expect_false(anyNA(out$conf.high))
  expect_true(all(out$conf.low < out$predicted))
  # character predictor
  d <- Salamanders
  d$spp <- as.character(d$spp)
  m <- glmmTMB::glmmTMB(
    count ~ spp + mined + cover + (1 | site),
    ziformula = ~ spp + mined,
    family = glmmTMB::truncated_poisson(),
    data = d
  )
  out <- ggpredict(m, "mined", type = "zero_inflated", condition = c(spp = "GP"), verbose = FALSE)
  expect_false(anyNA(out$conf.low))
  expect_true(all(out$conf.low < out$predicted))
})


test_that("zero-inflated CIs for ordered factors match those of unordered factors", {
  set.seed(123)
  d <- data.frame(g = sample(c("lo", "mid", "hi"), 400, replace = TRUE), x = rnorm(400))
  d$f <- factor(d$g, levels = c("lo", "mid", "hi"))
  d$o <- factor(d$g, levels = c("lo", "mid", "hi"), ordered = TRUE)
  d$y <- rpois(400, exp(0.3 + 0.3 * d$x + 0.4 * as.integer(d$f))) * rbinom(400, 1, 0.7)
  m_f <- glmmTMB::glmmTMB(y ~ x + f, ziformula = ~f, family = poisson, data = d)
  m_o <- glmmTMB::glmmTMB(y ~ x + o, ziformula = ~o, family = poisson, data = d)
  set.seed(1)
  out_f <- suppressWarnings(predict_response(m_f, "f", type = "zero_inflated", nsim = 5000))
  set.seed(1)
  out_o <- suppressWarnings(predict_response(m_o, "o", type = "zero_inflated", nsim = 5000))
  expect_equal(out_o$predicted, out_f$predicted, tolerance = 1e-3)
  expect_equal(out_o$conf.low, out_f$conf.low, tolerance = 0.02)
  expect_equal(out_o$conf.high, out_f$conf.high, tolerance = 0.02)
})

test_that("zero-inflated predictions without CI if simulation fails", {
  set.seed(123)
  d <- data.frame(g = factor(sample(c("lo", "hi"), 200, replace = TRUE)), x = rnorm(200))
  d$y <- rpois(200, exp(0.3 + 0.3 * d$x)) * rbinom(200, 1, 0.7)
  m <- glmmTMB::glmmTMB(y ~ x + g, ziformula = ~g, family = poisson, data = d)
  # the simulation returns the error or warning it caught
  for (sim_result in list(simpleError("simulation failed"), simpleWarning("simulation failed"))) {
    local_mocked_bindings(.simulate_zi_predictions = function(...) sim_result)
    out <- predict_response(m, "g", type = "zero_inflated", verbose = FALSE)
    expect_s3_class(out, "ggeffects")
    expect_true(all(is.na(out$conf.low)))
    expect_false(anyNA(out$predicted))
    expect_output(predict_response(m, "g", type = "zero_inflated"), "simulation failed")
  }
})

test_that("zero-inflated CIs with ordered and unordered factors held constant", {
  set.seed(123)
  d <- data.frame(g = sample(c("lo", "mid", "hi"), 400, replace = TRUE), h = factor(sample(c("a", "b"), 400, replace = TRUE)), x = rnorm(400))
  d$f <- factor(d$g, levels = c("lo", "mid", "hi"))
  d$o <- factor(d$g, levels = c("lo", "mid", "hi"), ordered = TRUE)
  d$y <- rpois(400, exp(0.3 + 0.3 * d$x + 0.4 * as.integer(d$f))) * rbinom(400, 1, 0.7)
  m_f <- glmmTMB::glmmTMB(y ~ x + f + h, ziformula = ~ f + h, family = poisson, data = d)
  m_o <- glmmTMB::glmmTMB(y ~ x + o + h, ziformula = ~ o + h, family = poisson, data = d)
  set.seed(1)
  out_f <- suppressWarnings(predict_response(m_f, "h", type = "zero_inflated", condition = c(f = "mid"), nsim = 5000))
  set.seed(1)
  out_o <- suppressWarnings(predict_response(m_o, "h", type = "zero_inflated", condition = c(o = "mid"), nsim = 5000))
  expect_false(anyNA(out_f$conf.low))
  expect_false(anyNA(out_o$conf.low))
  expect_equal(out_o$predicted, out_f$predicted, tolerance = 1e-3)
  expect_equal(out_o$conf.low, out_f$conf.low, tolerance = 0.02)
  expect_equal(out_o$conf.high, out_f$conf.high, tolerance = 0.02)
})

test_that("zero-inflated predictions consider link function and offset", {
  set.seed(123)
  n <- 500
  d <- data.frame(x = rnorm(n), z = rnorm(n), exposure = runif(n, 2, 8))
  is_zero <- rbinom(n, 1, 0.3)
  d$y1 <- (1 - is_zero) * rgamma(n, 3, 3 / (d$exposure * exp(0.3 * d$x)))
  d$y2 <- (1 - is_zero) * rbeta(n, 5 * plogis(0.5 * d$x), 5 * plogis(-0.5 * d$x))
  m1 <- glmmTMB::glmmTMB(
    y1 ~ x + offset(log(exposure)),
    ziformula = ~x,
    family = glmmTMB::ziGamma(link = "log"),
    data = d
  )
  m2 <- glmmTMB::glmmTMB(y2 ~ x, ziformula = ~x, family = glmmTMB::beta_family(), data = d)
  m3 <- glmmTMB::glmmTMB(y2 ~ x + poly(z, 2), ziformula = ~x, family = glmmTMB::beta_family(), data = d)
  for (model in list(m1, m2, m3)) {
    grid <- data.frame(x = -1:1, z = mean(d$z), exposure = mean(d$exposure))
    expected <- predict(model, newdata = grid, type = "response", se.fit = TRUE)
    for (fun in c(ggpredict, ggemmeans)) {
      set.seed(123)
      out <- fun(model, "x [-1,0,1]", type = "zero_inflated", nsim = 5000)
      expect_equal(out$predicted, expected$fit, tolerance = 1e-4, ignore_attr = TRUE)
      expect_equal(
        out$conf.high - out$conf.low,
        2 * qnorm(0.975) * expected$se.fit,
        tolerance = 0.05,
        ignore_attr = TRUE
      )
    }
  }
})

test_that("zero-inflated intervals consider contrasts, weights and negative values", {
  set.seed(123)
  n <- 600
  zi_data <- data.frame(
    x = rnorm(n),
    f = factor(sample(c("a", "b", "c"), n, replace = TRUE, prob = c(0.5, 0.3, 0.2)))
  )
  zi_data$count <- rpois(n, exp(0.5 + 0.3 * zi_data$x + 0.4 * (zi_data$f == "b"))) * rbinom(n, 1, 0.7)
  zi_data$negative <- rnorm(n, -5 + 0.5 * zi_data$x) * rbinom(n, 1, 0.7)
  zi_data$x2 <- 2 * zi_data$x
  # delta method, both components are simulated independently
  expect_ci <- function(out, model, newdata, tolerance = 0.05) {
    count <- predict(model, newdata = newdata, type = "link", se.fit = TRUE)
    zero <- predict(model, newdata = newdata, type = "zlink", se.fit = TRUE)
    mu <- insight::link_inverse(model)(count$fit)
    p <- plogis(zero$fit)
    gradient <- cbind((1 - p) * family(model)$mu.eta(count$fit), mu * p * (1 - p))
    se <- sqrt(rowSums((gradient * cbind(count$se.fit, zero$se.fit))^2))
    expect_equal(out$predicted, mu * (1 - p), tolerance = 1e-3, ignore_attr = TRUE)
    expect_equal(out$std.error, se, tolerance = tolerance, ignore_attr = TRUE)
    expect_equal(out$conf.low, mu * (1 - p) - 1.96 * se, tolerance = tolerance, ignore_attr = TRUE)
  }

  # focal levels in another order, contrasts of the model, and aliased coefficients
  m <- suppressMessages(glmmTMB::glmmTMB(
    count ~ f + x + x2,
    ziformula = ~ f + x + x2,
    family = poisson(),
    contrasts = list(f = "contr.sum"),
    data = zi_data
  ))
  grid <- data.frame(f = c("c", "a"), x = mean(zi_data$x), x2 = mean(zi_data$x2))
  set.seed(123)
  expect_no_warning(out <- ggpredict(m, "f [c,a]", type = "zero_inflated", nsim = 5000))
  expect_ci(out, m, grid)
  # factors are held constant at the most frequent level
  set.seed(123)
  out <- predict_response(m, "x [0]", type = "zero_inflated", margin = "mean_mode", condition = c(x2 = 0), nsim = 5000)
  expect_ci(out, m, data.frame(f = "a", x = 0, x2 = 0))

  # limits below zero
  m <- glmmTMB::glmmTMB(negative ~ x, ziformula = ~x, data = zi_data)
  set.seed(123)
  expect_ci(ggpredict(m, "x [0,1]", type = "zero_inflated", nsim = 5000), m, data.frame(x = 0:1))

  # both components use the weights
  m <- glmmTMB::glmmTMB(count ~ x + f, ziformula = ~ x * f, family = poisson(), data = zi_data)
  shares <- as.vector(prop.table(table(zi_data$f)))
  X <- cbind(1, 0:1, shares[2], shares[3])
  Z <- cbind(X, 0:1 * shares[2], 0:1 * shares[3])
  expected <- exp(X %*% glmmTMB::fixef(m)$cond) * (1 - plogis(Z %*% glmmTMB::fixef(m)$zi))
  out <- ggemmeans(m, "x [0,1]", type = "zero_inflated", weights = "proportional")
  expect_equal(out$predicted, as.vector(expected), tolerance = 1e-4)
  out <- ggemmeans(m, "x [0,1]", type = "zi_prob", weights = "proportional")
  expect_equal(out$predicted, as.vector(plogis(Z %*% glmmTMB::fixef(m)$zi)), tolerance = 1e-4)
  # no intervals requested
  out <- ggemmeans(m, "x [0,1]", type = "zero_inflated", weights = "proportional", ci_level = NA)
  expect_null(out$conf.low)
  expect_equal(out$predicted, as.vector(expected), tolerance = 1e-4)

  # prediction intervals of proportions
  zi_data$prop <- rbeta(n, 5 * plogis(0.5 * zi_data$x), 5 * plogis(-0.5 * zi_data$x)) * rbinom(n, 1, 0.7)
  m <- glmmTMB::glmmTMB(prop ~ x, ziformula = ~1, family = glmmTMB::beta_family(), data = zi_data)
  for (fun in c(ggpredict, ggemmeans)) {
    out1 <- fun(m, "x [0,1]", type = "zero_inflated")
    out2 <- fun(m, "x [0,1]", type = "zero_inflated", interval = "prediction")
    expect_true(all(out2$conf.low < out1$conf.low & out2$conf.high > out1$conf.high))
    expect_true(all(out2$conf.low > 0 & out2$conf.high < 1))
  }
})

test_that("zero-inflated predictions, factor() in the formula and nested terms", {
  skip_if_not_installed("emmeans")
  set.seed(123)
  n <- 600
  zi_nested <- data.frame(
    x = rnorm(n),
    num = sample(c(2, 5, 7), n, replace = TRUE),
    g = factor(sample(c("u", "v"), n, replace = TRUE)),
    h = factor(sample(c("s1", "s2"), n, replace = TRUE))
  )
  zi_nested$f <- factor(zi_nested$num)
  zi_nested$site <- factor(paste0(zi_nested$g, zi_nested$h))
  zi_nested$y <- rpois(n, exp(0.5 + 0.3 * zi_nested$x + 0.4 * (zi_nested$num == 5) + 0.3 * (zi_nested$h == "s2")))
  zi_nested$y <- zi_nested$y * rbinom(n, 1, 0.7)

  # `factor()` has the levels of the model data
  m1 <- glmmTMB::glmmTMB(y ~ x + factor(num), ziformula = ~ factor(num), family = poisson(), data = zi_nested)
  m2 <- glmmTMB::glmmTMB(y ~ x + f, ziformula = ~f, family = poisson(), data = zi_nested)
  for (i in list(c("x [0,1]", "x [0,1]"), c("num [7,2]", "f [7,2]"))) {
    set.seed(123)
    out1 <- ggpredict(m1, i[1], type = "zero_inflated", condition = if (i[1] == "x [0,1]") c(num = 5))
    set.seed(123)
    out2 <- ggpredict(m2, i[2], type = "zero_inflated", condition = if (i[1] == "x [0,1]") c(f = "5"))
    out2 <- out2[match(as.character(out1$x), as.character(out2$x)), ]
    expect_equal(out1$predicted, out2$predicted, tolerance = 1e-5)
    expect_equal(out1$conf.high - out1$conf.low, out2$conf.high - out2$conf.low, tolerance = 0.1)
  }

  # nested terms, all combinations exist
  m1 <- glmmTMB::glmmTMB(y ~ g / h, ziformula = ~g, family = poisson(), data = zi_nested)
  m2 <- glmmTMB::glmmTMB(y ~ g * h, ziformula = ~g, family = poisson(), data = zi_nested)
  expect_error(suppressMessages(ggemmeans(m1, "h", type = "zero_inflated")), regex = "nested")
  out1 <- suppressMessages(ggemmeans(m1, c("h", "g"), type = "zero_inflated"))
  out2 <- suppressMessages(ggemmeans(m2, c("h", "g"), type = "zero_inflated"))
  expect_equal(out1$predicted, out2$predicted, tolerance = 1e-5)
  expect_equal(out1$conf.low, out2$conf.low, tolerance = 0.1)

  # nested terms in the count model do not matter for zero-inflation probabilities
  m1 <- glmmTMB::glmmTMB(y ~ g / h, ziformula = ~h, family = poisson(), data = zi_nested)
  out <- suppressMessages(ggemmeans(m1, "h", type = "zi_prob"))
  expect_equal(out$predicted, plogis(cumsum(glmmTMB::fixef(m1)$zi)), tolerance = 1e-5, ignore_attr = TRUE)

  # nested terms, each site is part of one group
  m <- suppressMessages(glmmTMB::glmmTMB(y ~ g / site, ziformula = ~g, family = poisson(), data = zi_nested))
  set.seed(123)
  out <- as.data.frame(suppressMessages(ggemmeans(m, c("site", "g"), type = "zero_inflated")))
  exists <- substr(out$x, 1, 1) == out$group
  expect_identical(is.na(out$predicted), !exists)
  newdata <- data.frame(site = out$x, g = out$group)[exists, ]
  expected <- predict(m, newdata = newdata, type = "response", se.fit = TRUE)
  expect_equal(out$predicted[exists], expected$fit, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$std.error[exists], expected$se.fit, tolerance = 0.1, ignore_attr = TRUE)

  # rank deficient
  zi_nested$x2 <- 2 * zi_nested$x
  m <- suppressMessages(glmmTMB::glmmTMB(y ~ x + x2, ziformula = ~1, family = poisson(), data = zi_nested))
  expect_message(
    out <- ggemmeans(m, "x [2,3]", type = "zero_inflated", verbose = FALSE),
    regex = "not estimable"
  )
  expect_null(out)
  m <- lm(y ~ x + x2, data = zi_nested)
  expect_message(
    out <- predict_response(m, "x [2,3]", margin = "marginalmeans", verbose = FALSE),
    regex = "not estimable"
  )
  expect_null(out)

  # coefficient for "x2" is fixed at zero
  m1 <- glmmTMB::glmmTMB(
    y ~ g + x2,
    ziformula = ~g,
    family = poisson(),
    data = zi_nested,
    map = list(beta = factor(c(1, 2, NA))),
    start = list(beta = c(0, 0, 0))
  )
  m2 <- glmmTMB::glmmTMB(y ~ g, ziformula = ~g, family = poisson(), data = zi_nested)
  set.seed(123)
  out1 <- ggemmeans(m1, "g", type = "zero_inflated")
  set.seed(123)
  out2 <- ggemmeans(m2, "g", type = "zero_inflated")
  expect_equal(out1$predicted, out2$predicted, tolerance = 1e-4)
  expect_equal(out1$std.error, out2$std.error, tolerance = 0.1)
})

test_that("zero-inflated prediction intervals, confidence limit below zero", {
  set.seed(3)
  zi_small <- data.frame(x = runif(40))
  zi_small$y <- rgamma(40, 2, 2 * (0.1 + 0.5 * zi_small$x)) * rbinom(40, 1, 0.7)
  m <- glmmTMB::glmmTMB(y ~ x, ziformula = ~1, family = glmmTMB::ziGamma(), data = zi_small)
  expect_no_warning(
    out <- ggpredict(m, "x [0,0.5,1]", type = "zero_inflated", interval = "prediction")
  )
  expect_true(all(out$conf.low >= 0 & out$conf.low < out$predicted & out$conf.high > out$predicted))

  # imprecise prediction, with a standard error that exceeds the prediction
  m <- glmmTMB::glmmTMB(y ~ x, ziformula = ~1, family = glmmTMB::ziGamma("log"), data = zi_small)
  out <- data.frame(predicted = 0.05, conf.low = 0, conf.high = 0.35, std.error = 0.16)
  pi <- .add_residual_variance(out, m, tcrit = 1.96)
  expect_equal(pi$conf.low, 0, tolerance = 1e-10)
  distance <- sqrt(log(0.35 / 0.05)^2 + 1.96^2 * insight::get_sigma(m)^2)
  expect_equal(pi$conf.high, 0.05 * exp(distance), tolerance = 1e-6)
})

test_that("zero-inflated prediction intervals, inverse and square root link", {
  set.seed(123)
  n <- 500
  zi_gamma <- data.frame(x = runif(n))
  zi_gamma$y <- rgamma(n, 4, 4 * (0.5 + 0.4 * zi_gamma$x)) * rbinom(n, 1, 0.7)
  zi_gamma$count <- rpois(n, (1 + zi_gamma$x)^2) * rbinom(n, 1, 0.7)
  m1 <- glmmTMB::glmmTMB(y ~ x, ziformula = ~1, family = glmmTMB::ziGamma(), data = zi_gamma)
  m2 <- glmmTMB::glmmTMB(count ~ x, ziformula = ~1, family = poisson("sqrt"), data = zi_gamma)
  for (m in list(m1, m2)) {
    for (fun in c(ggpredict, ggemmeans)) {
      set.seed(123)
      out1 <- fun(m, "x [0,0.5,1]", type = "zero_inflated")
      set.seed(123)
      out2 <- fun(m, "x [0,0.5,1]", type = "zero_inflated", interval = "prediction")
      # variances are added on the log scale
      residual_variance <- insight::get_sigma(m)^2
      std_error <- sqrt((out1$std.error / out1$predicted)^2 + residual_variance)
      expect_equal(out2$std.error, out1$predicted * std_error, tolerance = 1e-3, ignore_attr = TRUE)
      distance <- function(limit) sqrt(log(limit / out1$predicted)^2 + qnorm(0.975)^2 * residual_variance)
      expect_equal(out2$conf.low, out1$predicted * exp(-distance(out1$conf.low)), tolerance = 1e-3)
      expect_equal(out2$conf.high, out1$predicted * exp(distance(out1$conf.high)), tolerance = 1e-3)
    }
  }
})
