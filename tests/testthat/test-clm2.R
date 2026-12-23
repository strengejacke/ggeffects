skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("ordinal")
skip_if_not_installed("MASS")
skip_if_not_installed("emmeans")
skip_if_not_installed("effects")
skip_if_not_installed("withr")

withr::with_package(
  "MASS",
  test_that("ggpredict, clm2", {
    data(housing, package = "MASS")
    m1 <- ordinal::clm2(Sat ~ Infl + Type + Cont, weights = Freq, data = housing)
    # ggpredict
    p <- ggpredict(m1, "Infl")
    expect_equal(p$predicted[1], 0.3784494, tolerance = 1e-3)
    expect_s3_class(p, "data.frame")
    expect_snapshot(print(p))
    # ggeffect
    p <- ggeffect(m1, "Infl")
    expect_equal(p$predicted[1], 0.457877729905463, tolerance = 1e-3)
    expect_s3_class(ggeffect(m1, c("Infl", "Type")), "data.frame")
    # ggemmeans
    expect_error(ggemmeans(m1, "Infl"), regex = "Can't handle")
  })
)

test_that("ggpredict, clm2, predictors held constant", {
  set.seed(123)
  d <- data.frame(x = rnorm(200), z = rnorm(200), f = factor(rep_len(c("a", "b", "c"), 200)))
  d$y <- cut(d$x + rlogis(200), c(-Inf, -1, 1, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
  m1 <- ordinal::clm2(y ~ x + z + f, data = d)
  m2 <- ordinal::clm(y ~ x + z + f, data = d)
  newdata <- data.frame(x = c(0.123, 1), z = mean(d$z), f = "a")
  expected <- predict(m2, newdata = newdata, type = "prob")$fit
  pr <- ggpredict(m1, "x [0.123, 1]", verbose = FALSE)
  expect_identical(as.character(pr$response.level), rep(c("low", "mid", "high"), 2))
  expect_equal(pr$predicted, as.vector(t(expected)), tolerance = 1e-4)
  # two focal terms
  pr <- ggpredict(m1, c("x [0.123, 1]", "f"), verbose = FALSE)
  expect_identical(nrow(pr), 18L)
  out <- pr[pr$group == "a", ]
  expect_equal(out$predicted[order(out$x)], as.vector(t(expected)), tolerance = 1e-4)
  # term with factor(), in the formula for the location or for the scale
  d$num <- as.numeric(d$f)
  m1 <- ordinal::clm2(y ~ x + z + factor(num), data = d)
  pr <- ggpredict(m1, "x [0.123, 1]", verbose = FALSE)
  expect_equal(pr$predicted, as.vector(t(expected)), tolerance = 1e-4)
  m1 <- ordinal::clm2(y ~ x, scale = ~ factor(num), data = d)
  m2 <- ordinal::clm(y ~ x, scale = ~f, data = d)
  expected <- predict(m2, newdata = newdata, type = "prob")$fit
  pr <- ggpredict(m1, "x [0.123, 1]", verbose = FALSE)
  expect_equal(pr$predicted, as.vector(t(expected)), tolerance = 1e-3)
})

test_that("ggpredict, clm2, order and type of factors", {
  set.seed(123)
  d <- data.frame(x = rnorm(300), f = factor(rep_len(c("c", "a", "b"), 300)))
  d$char <- as.character(d$f)
  d$ord <- factor(d$f, ordered = TRUE)
  d$y <- cut(d$x + as.numeric(d$f) + rlogis(300), c(-Inf, 1, 3, Inf), ordered_result = TRUE)
  newdata <- data.frame(x = mean(d$x), f = factor(c("a", "b", "c")))
  expected <- predict(ordinal::clm(y ~ x + f, data = d), newdata = newdata, type = "prob")$fit
  models <- list(
    f = ordinal::clm2(y ~ x + f, data = d),
    char = ordinal::clm2(y ~ x + char, data = d),
    ord = ordinal::clm2(y ~ x + ord, data = d)
  )
  for (i in names(models)) {
    for (focal in c("%s [c,b,a]", "%s [a,b,c]", "%s")) {
      pr <- ggpredict(models[[i]], sprintf(focal, i), verbose = FALSE)
      pr <- pr[order(as.character(pr$x)), ]
      expect_equal(pr$predicted, as.vector(t(expected)), tolerance = 1e-3)
    }
  }
})
