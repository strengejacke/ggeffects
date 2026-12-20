skip_on_cran()
skip_if_not_installed("lme4")
skip_if_not_installed("lmerTest")

# fixed-effects SEs are computed from vcov(model), not from lme4's dense
# (q + p)^2 covariance matrix of random and fixed effects (#636)

set.seed(1)
d <- data.frame(
  y = rnorm(300),
  x = rnorm(300),
  x2 = runif(300, 0.1, 1),
  f = factor(sample(letters[1:3], 300, TRUE)),
  g = factor(sample.int(15, 300, TRUE)),
  w = runif(300, 0.5, 2),
  off = runif(300),
  chr = sample(c("u", "v"), 300, TRUE)
)
d$x4 <- 2 * d$x
re <- rnorm(15, sd = 1)[d$g]
d$cnt <- rpois(300, exp(0.3 * d$x + re))
d$b <- rbinom(300, 1, plogis(0.5 * d$x + (d$f == "b") + re))

models <- list(
  factor = list(lme4::lmer(y ~ x + f + (1 | g), d), c("x [-1,0,1]", "f")),
  interaction = list(lme4::lmer(y ~ x * f + (1 | g), d), c("x [-1,0]", "f")),
  poly = list(lme4::lmer(y ~ poly(x, 2) + f + (1 | g), d), "x"),
  ns = list(lme4::lmer(y ~ splines::ns(x, 3) + (1 | g), d), "x"),
  log = list(lme4::lmer(y ~ log(x2) + f + (1 | g), d), "x2 [0.2,0.5,1]"),
  offset = list(lme4::lmer(y ~ x + offset(off) + (1 | g), d), "x"),
  weights = list(lme4::lmer(y ~ x + f + (1 | g), d, weights = w), "f"),
  character = list(lme4::lmer(y ~ x + chr + (1 | g), d), "chr"),
  slope = list(suppressMessages(lme4::lmer(y ~ x + f + (x | g), d)), "x"),
  binomial = list(lme4::glmer(b ~ x + f + (1 | g), d, family = binomial), c("x", "f")),
  poisson = list(lme4::glmer(cnt ~ x + f + (1 | g), d, family = poisson), "f"),
  rank_deficient = list(suppressMessages(lme4::lmer(y ~ x + x4 + f + (1 | g), d)), "x"),
  lmerTest = list(lmerTest::lmer(y ~ x + f + (1 | g), d), "f")
)

test_that("fixed-effects SEs equal lme4's predict(se.fit = TRUE)", {
  for (nm in names(models)) {
    m <- models[[nm]][[1]]
    dg <- suppressMessages(data_grid(m, models[[nm]][[2]]))
    se <- .fixed_effects_se(m, dg)
    expect_false(is.null(se), info = nm)
    lme4_se <- suppressWarnings(stats::predict(
      m,
      newdata = dg,
      re.form = NA,
      type = "link",
      se.fit = TRUE,
      allow.new.levels = TRUE
    ))$se.fit
    expect_equal(se, as.vector(lme4_se), tolerance = 1e-10, info = nm)
  }
})

test_that("predict_response() returns the same results as with lme4 SEs", {
  for (nm in names(models)) {
    m <- models[[nm]][[1]]
    terms <- models[[nm]][[2]]
    new <- suppressMessages(predict_response(m, terms))
    old <- testthat::with_mocked_bindings(
      suppressMessages(predict_response(m, terms)),
      .fixed_effects_se = function(...) NULL
    )
    for (col in c("x", "predicted", "std.error", "conf.low", "conf.high")) {
      expect_equal(new[[col]], old[[col]], tolerance = 1e-10, info = paste(nm, col))
    }
  }
})

test_that("predict_response() with condition equals lme4 SEs", {
  m <- models$factor[[1]]
  new <- predict_response(m, "f", condition = c(x = 0.5))
  old <- testthat::with_mocked_bindings(
    predict_response(m, "f", condition = c(x = 0.5)),
    .fixed_effects_se = function(...) NULL
  )
  expect_equal(new$conf.low, old$conf.low, tolerance = 1e-10)
  expect_equal(new$std.error, old$std.error, tolerance = 1e-10)
})

test_that("predict_response() fixed CIs do not build lme4's dense covariance", {
  skip_if_not(exists("vcov_full", asNamespace("lme4")))
  testthat::local_mocked_bindings(
    vcov_full = function(...) stop("dense vcov", call. = FALSE),
    .package = "lme4"
  )
  m <- models$factor[[1]]
  out <- suppressMessages(predict_response(m, "x [-1,0,1]"))
  expect_true(all(is.finite(out$conf.low)))
  expect_true(all(out$conf.low < out$predicted))
  m <- models$binomial[[1]]
  out <- suppressMessages(predict_response(m, "f"))
  expect_true(all(is.finite(out$conf.high)))
})

test_that("fixed-effects SEs return NULL when they cannot be computed", {
  m <- models$factor[[1]]
  expect_null(.fixed_effects_se(m, data.frame(x = 1, f = "zzz", stringsAsFactors = FALSE)))
})
