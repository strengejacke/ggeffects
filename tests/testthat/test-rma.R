skip_on_cran()
skip_if_not_installed("metafor")
skip_if_not_installed("metadat")

# the data must be available in the global environment, insight cannot recover it from the model
assign("dat_rma", metafor::escalc(
  measure = "RR",
  ai = tpos, bi = tneg, ci = cpos, di = cneg,
  data = metadat::dat.bcg
), envir = globalenv())
m <- metafor::rma(yi, vi, mods = ~ ablat + year, data = dat_rma)

test_that("ggpredict() matches metafor::predict() for rma models", {
  out <- ggpredict(m, "ablat [13, 55]", condition = c(year = 1970))
  ref <- predict(m, newmods = cbind(c(13, 55), 1970))
  expect_equal(out$predicted, as.vector(ref$pred), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$std.error, as.vector(ref$se), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.low, as.vector(ref$ci.lb), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.high, as.vector(ref$ci.ub), tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("ggpredict() for rma models does not list the effect size as adjusted term", {
  out <- ggpredict(m, "ablat")
  expect_named(attributes(out)$constant.values, "year")
})

test_that("ggpredict() for rma models with a categorical moderator", {
  m2 <- metafor::rma(yi, vi, mods = ~ factor(alloc), data = dat_rma)
  out <- ggpredict(m2, "alloc")
  ref <- predict(m2, newmods = rbind(c(0, 0), c(1, 0), c(0, 1)))
  expect_identical(nrow(out), 3L)
  expect_equal(sort(out$predicted), sort(as.vector(ref$pred)), tolerance = 1e-4)
})

test_that("ggpredict() for rma models uses ci_level and interval", {
  out <- ggpredict(m, "ablat [13, 55]", condition = c(year = 1970), ci_level = 0.9)
  ref <- predict(m, newmods = cbind(c(13, 55), 1970), level = 90)
  expect_equal(out$conf.low, as.vector(ref$ci.lb), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.high, as.vector(ref$ci.ub), tolerance = 1e-4, ignore_attr = TRUE)

  out <- ggpredict(m, "ablat [13, 55]", condition = c(year = 1970), interval = "prediction")
  ref <- predict(m, newmods = cbind(c(13, 55), 1970))
  expect_equal(out$conf.low, as.vector(ref$pi.lb), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.high, as.vector(ref$pi.ub), tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("ggpredict() for rma.mv models matches metafor::predict()", {
  m3 <- metafor::rma.mv(yi, vi, mods = ~ ablat + year, random = ~ 1 | trial, data = dat_rma)
  out <- ggpredict(m3, "ablat [13, 55]", condition = c(year = 1970))
  ref <- predict(m3, newmods = cbind(c(13, 55), 1970))
  expect_equal(out$predicted, as.vector(ref$pred), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$std.error, as.vector(ref$se), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.low, as.vector(ref$ci.lb), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$conf.high, as.vector(ref$ci.ub), tolerance = 1e-4, ignore_attr = TRUE)
  expect_named(attributes(ggpredict(m3, "ablat"))$constant.values, "year")

  m4 <- metafor::rma.mv(yi, vi, mods = ~ factor(alloc), random = ~ 1 | trial, data = dat_rma)
  out <- ggpredict(m4, "alloc")
  ref <- predict(m4, newmods = rbind(c(0, 0), c(1, 0), c(0, 1)))
  expect_identical(nrow(out), 3L)
  expect_equal(sort(out$predicted), sort(as.vector(ref$pred)), tolerance = 1e-4)
})
