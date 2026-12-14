skip_on_cran()
skip_if_not_installed("spatialreg")
skip_if_not_installed("spdep")

data(oldcol, package = "spdep")
lw <- spdep::nb2listw(COL.nb)
m_lag <- spatialreg::lagsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw)
m_err <- spatialreg::errorsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw)
skip_if_not(
  isTRUE(tryCatch(insight::model_info(m_lag, verbose = FALSE)$is_linear, error = function(e) FALSE)),
  "insight version without Sarlm support"
)

test_that("ggpredict, Sarlm", {
  for (m in list(m_lag, m_err)) {
    out <- ggpredict(m, "INC [5, 10, 20]")
    b <- coef(m)[c("(Intercept)", "INC", "HOVAL")]
    x <- cbind(1, c(5, 10, 20), mean(COL.OLD$HOVAL))
    expect_equal(out$predicted, as.vector(x %*% b), tolerance = 1e-6, ignore_attr = TRUE)
    se <- sqrt(rowSums((x %*% vcov(m)[names(b), names(b)]) * x))
    expect_equal(out$conf.low, out$predicted - qnorm(0.975) * se, tolerance = 1e-6, ignore_attr = TRUE)
    expect_equal(out$conf.high, out$predicted + qnorm(0.975) * se, tolerance = 1e-6, ignore_attr = TRUE)
  }
  # error model: same as the trend of predict.Sarlm()
  nd <- data.frame(INC = c(5, 10, 20), HOVAL = mean(COL.OLD$HOVAL))
  trend <- as.vector(attr(predict(m_err, newdata = nd), "trend"))
  expect_equal(ggpredict(m_err, "INC [5, 10, 20]")$predicted, trend, tolerance = 1e-6, ignore_attr = TRUE)
})
