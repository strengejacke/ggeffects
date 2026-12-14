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
  # match predictions to the rows of `newmods` by level, not by sorted values
  expect_setequal(as.character(out$x), c("alternate", "random", "systematic"))
  out <- out[match(c("alternate", "random", "systematic"), as.character(out$x)), ]
  expect_equal(out$predicted, as.vector(ref$pred), tolerance = 1e-4, ignore_attr = TRUE)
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
  # match predictions to the rows of `newmods` by level, not by sorted values
  expect_setequal(as.character(out$x), c("alternate", "random", "systematic"))
  out <- out[match(c("alternate", "random", "systematic"), as.character(out$x)), ]
  expect_equal(out$predicted, as.vector(ref$pred), tolerance = 1e-4, ignore_attr = TRUE)
})

# models with data-dependent terms are fitted outside of `test_that()`, because
# insight recovers the data from the calling environment
m5 <- metafor::rma(yi, vi, mods = ~ poly(ablat, 2), data = dat_rma)
m6 <- metafor::rma(yi, vi, mods = ~ scale(ablat), data = dat_rma)

test_that("ggpredict() for rma models uses the attributes of data-dependent terms", {
  at <- c(20, 40, 50)
  out <- ggpredict(m5, "ablat [20, 40, 50]")
  ref <- predict(m5, newmods = unname(predict(poly(dat_rma$ablat, 2), at)))
  expect_equal(out$predicted, as.vector(ref$pred), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$std.error, as.vector(ref$se), tolerance = 1e-4, ignore_attr = TRUE)

  out <- ggpredict(m6, "ablat [20, 40, 50]")
  ref <- predict(m6, newmods = (at - mean(dat_rma$ablat)) / stats::sd(dat_rma$ablat))
  expect_equal(out$predicted, as.vector(ref$pred), tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("ggpredict() for rma location-scale models dispatches to predict()", {
  m7 <- metafor::rma(yi, vi, mods = ~ ablat, scale = ~ year, data = dat_rma)
  out <- ggpredict(m7, "ablat [20, 40]")
  ref <- predict(m7, newmods = c(20, 40), newscale = mean(dat_rma$year))
  expect_equal(out$predicted, as.vector(ref$pred), tolerance = 1e-4, ignore_attr = TRUE)
})
