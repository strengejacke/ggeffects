skip_on_os(c("mac", "solaris"))
skip_if_not_installed("bife")

data("psid", package = "bife")
m <- bife::bife(
  LFP ~ AGE + I(INCH / 1000) + KID1 + KID2 + KID3 | ID,
  data = psid,
  bias_corr = "ana"
)

test_that("ggpredict() supports bife models", {
  out <- ggpredict(m, "AGE [18,40,64]")
  expect_s3_class(out, "ggeffects")
  expect_identical(out$x, c(18, 40, 64))
  expect_true(all(out$predicted > 0 & out$predicted < 1))
  # on the logit scale, predictions differ by the AGE coefficient times the age difference
  expect_equal(
    diff(stats::qlogis(out$predicted)),
    unname(stats::coef(m)["AGE"] * c(22, 24)),
    tolerance = 1e-6
  )
  expect_s3_class(ggpredict(m, c("AGE [20,40,60]", "KID1 [0,1]")), "data.frame")
})
