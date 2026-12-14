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

# reference: all spatial units get the same covariate profile and
# spatialreg's own `predict()` returns the response for them
sarlm_reference <- function(m, inc, pred.type) {
  vapply(inc, function(v) {
    nd <- COL.OLD
    nd$INC <- v
    nd$HOVAL <- mean(COL.OLD$HOVAL)
    mean(suppressWarnings(predict(m, newdata = nd, listw = lw, pred.type = pred.type)))
  }, numeric(1))
}

m_mixed <- spatialreg::lagsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw, Durbin = TRUE)
m_merr <- spatialreg::errorsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw, Durbin = TRUE)
m_sac <- spatialreg::sacsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw)
m_part <- spatialreg::lagsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw, Durbin = ~INC)

test_that("ggpredict, Sarlm, predictions match spatialreg::predict()", {
  inc <- c(5, 10, 20)
  models <- list(
    list(m_lag, "TC"),
    list(m_mixed, "TC"),
    list(m_sac, "TC"),
    list(m_part, "TC"),
    list(m_err, "trend"),
    list(m_merr, "trend")
  )
  for (i in models) {
    out <- ggpredict(i[[1]], "INC [5, 10, 20]")
    expect_equal(out$predicted, sarlm_reference(i[[1]], inc, i[[2]]), tolerance = 1e-6, ignore_attr = TRUE)
  }
  # the lag model differs from X beta by the factor 1 / (1 - rho)
  b <- coef(m_lag)[c("(Intercept)", "INC", "HOVAL")]
  x <- cbind(1, inc, mean(COL.OLD$HOVAL))
  expect_equal(
    ggpredict(m_lag, "INC [5, 10, 20]")$predicted,
    as.vector(x %*% b) / (1 - m_lag$rho),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  # error model: X beta
  b <- coef(m_err)[c("(Intercept)", "INC", "HOVAL")]
  expect_equal(
    ggpredict(m_err, "INC [5, 10, 20]")$predicted,
    as.vector(x %*% b),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
})

test_that("ggpredict, Sarlm, standard errors match finite-difference delta method", {
  nd <- COL.OLD
  nd$INC <- 10
  nd$HOVAL <- mean(COL.OLD$HOVAL)
  for (m in list(m_lag, m_mixed)) {
    nms <- names(coef(m))
    g <- function(p) {
      m2 <- m
      m2$rho <- p[1]
      m2$coefficients <- stats::setNames(p[-1], nms[-1])
      mean(predict(m2, newdata = nd, listw = lw, pred.type = "TC"))
    }
    p0 <- c(m$rho, coef(m)[-1])
    h <- 1e-5
    jac <- vapply(seq_along(p0), function(i) {
      e <- numeric(length(p0))
      e[i] <- h
      (g(p0 + e) - g(p0 - e)) / (2 * h)
    }, numeric(1))
    vc <- vcov(m)[nms, nms]
    se <- sqrt(drop(jac %*% vc %*% jac))
    out <- ggpredict(m, "INC [10]")
    expect_equal(out$std.error, se, tolerance = 1e-4, ignore_attr = TRUE)
    expect_equal(out$conf.high - out$conf.low, 2 * qnorm(0.975) * se, tolerance = 1e-4, ignore_attr = TRUE)
  }
})

test_that("ggpredict, Sarlm, other weights styles", {
  lw_b <- spdep::nb2listw(COL.nb, style = "B")
  m_b <- spatialreg::lagsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw_b)
  expect_error(ggpredict(m_b, "INC [5, 10]"), regex = "row-standardised")
  # error models without lagged predictors do not depend on the weights
  m_eb <- spatialreg::errorsarlm(CRIME ~ INC + HOVAL, data = COL.OLD, listw = lw_b)
  b <- coef(m_eb)[c("(Intercept)", "INC", "HOVAL")]
  expect_equal(
    ggpredict(m_eb, "INC [5, 10]")$predicted,
    as.vector(cbind(1, c(5, 10), mean(COL.OLD$HOVAL)) %*% b),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
})
