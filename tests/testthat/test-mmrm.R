test_that("ggpredict matches mmrm estimates and intervals to grid rows", {
  skip_if_not_installed("mmrm")
  skip_if_not_installed("emmeans")

  model <- mmrm::mmrm(
    FEV1 ~ ARMCD * AVISIT * FEV1_BL + us(AVISIT | USUBJID),
    data = mmrm::fev_data
  )
  terms <- c("ARMCD", "FEV1_BL [30,50]")
  expect_no_warning(predictions <- ggpredict(model, terms, ci_level = 0.9))
  reference <- as.data.frame(suppressMessages(emmeans::emmeans(
    model, ~ ARMCD | FEV1_BL, at = list(FEV1_BL = c(30, 50), AVISIT = "VIS1"),
    level = 0.9
  )))

  reference <- reference[order(reference$ARMCD, reference$FEV1_BL), ]

  expect_equal(nrow(predictions), nrow(reference))
  expect_equal(as.character(predictions$x), as.character(reference$ARMCD))
  expect_equal(as.numeric(as.character(predictions$group)), reference$FEV1_BL)
  expect_equal(predictions$predicted, reference$emmean)
  expect_equal(predictions$std.error, reference$SE)
  expect_equal(predictions$conf.low, reference$lower.CL)
  expect_equal(predictions$conf.high, reference$upper.CL)

  expect_no_warning(without_ci <- ggpredict(model, terms, ci_level = NA))
  expect_equal(without_ci$predicted, reference$emmean)
  expect_false("conf.low" %in% names(without_ci))

  expect_no_warning(three_terms <- ggpredict(model, c("FEV1_BL [30,50]", "ARMCD", "AVISIT")))
  expect_equal(nrow(three_terms), 16L)
  expect_true(all(is.finite(three_terms$conf.low)))
})

test_that("mmrm has zero uncertainty at a zero contrast", {
  skip_if_not_installed("mmrm")

  model <- mmrm::mmrm(
    FEV1 ~ 0 + FEV1_BL + us(AVISIT | USUBJID),
    data = mmrm::fev_data
  )
  predictions <- ggpredict(model, "FEV1_BL [0,20]")
  expect_equal(predictions$predicted[1], 0)
  expect_equal(predictions$std.error[1], 0)
  expect_equal(predictions$conf.low[1], 0)
  expect_equal(predictions$conf.high[1], 0)
  expect_gt(predictions$std.error[2], 0)
})
