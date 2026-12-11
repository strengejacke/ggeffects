skip_on_cran()
skip_on_os(c("mac", "solaris", "linux"))

skip_if_not_installed("emmeans")
skip_if_not_installed("GLMMadaptive")
skip_if_not_installed("lme4")
skip_if_not_installed("withr")

test_that("ggpredict", {
  data(fish, package = "ggeffects")
  set.seed(123)
  m1 <- GLMMadaptive::mixed_model(
    count ~ child + camper,
    random = ~ 1 | persons,
    zi_fixed = ~ child + livebait,
    zi_random = ~ 1 | persons,
    data = fish,
    family = GLMMadaptive::zi.poisson()
  )
  m2 <- GLMMadaptive::mixed_model(
    nofish ~ xb + zg,
    random = ~ 1 | persons,
    data = fish,
    family = binomial
  )
  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      set.seed(123)
      expect_message(expect_message(
        {
          p <- ggpredict(m1, c("child", "camper"), type = "zero_inflated")
        },
        regex = "You are calculating adjusted"
      ), regex = "Results for MixMod-objects")
      expect_equal(p$predicted[1], 2.040251, tolerance = 1e-2)
    }
  )

  set.seed(123)
  p <- ggpredict(m1, c("child", "camper"), type = "zero_inflated_random", condition = c(count = 3.296), verbose = FALSE)
  expect_equal(p$predicted[1], 4.982773, tolerance = 1e-2)

  set.seed(123)
  p <- ggpredict(m1, c("child", "camper"), type = "zero_inflated_random", condition = c(count = 0), verbose = FALSE)
  expect_equal(p$predicted[1], 0.5115884, tolerance = 1e-2)

  set.seed(123)
  p <- ggemmeans(m1, c("child", "camper"), type = "zero_inflated", verbose = FALSE)
  expect_equal(p$predicted[1], 1.816723, tolerance = 1e-2)

  set.seed(123)
  p <- ggemmeans(m1, c("child", "camper"), type = "zero_inflated", interval = "prediction", verbose = FALSE)
  expect_equal(p$predicted[1], 1.816723, tolerance = 1e-2)

  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      expect_message(expect_message(expect_message(ggpredict(m1, c("child", "camper"), type = "fixed"))))
    }
  )
  withr::with_options(
    list(ggeffects_warning_bias_correction = TRUE),
    {
      expect_message(expect_message(expect_message(expect_message(ggpredict(m2, "zg", type = "zero_inflated")))))
    }
  )
})

test_that("ggpredict, zero-inflated, ordered factors", {
  set.seed(123)
  d <- data.frame(g = sample(c("lo", "mid", "hi"), 400, replace = TRUE), x = rnorm(400), id = rep(1:40, each = 10))
  d$f <- factor(d$g, levels = c("lo", "mid", "hi"))
  d$o <- factor(d$g, levels = c("lo", "mid", "hi"), ordered = TRUE)
  d$y <- rpois(400, exp(0.3 + 0.3 * d$x + 0.4 * as.integer(d$f))) * rbinom(400, 1, 0.7)
  m_f <- GLMMadaptive::mixed_model(
    y ~ x + f,
    random = ~ 1 | id,
    zi_fixed = ~f,
    family = GLMMadaptive::zi.poisson(),
    data = d
  )
  m_o <- GLMMadaptive::mixed_model(
    y ~ x + o,
    random = ~ 1 | id,
    zi_fixed = ~o,
    family = GLMMadaptive::zi.poisson(),
    data = d
  )
  set.seed(1)
  out_f <- suppressMessages(ggpredict(m_f, "f", type = "zero_inflated", nsim = 5000))
  set.seed(1)
  out_o <- suppressMessages(ggpredict(m_o, "o", type = "zero_inflated", nsim = 5000))
  expect_equal(out_o$predicted, out_f$predicted, tolerance = 0.02)
  expect_equal(out_o$conf.low, out_f$conf.low, tolerance = 0.02)
  expect_equal(out_o$conf.high, out_f$conf.high, tolerance = 0.02)
})

test_that("ggpredict, ggemmeans, zero-inflated, character predictors", {
  # character predictors are sorted by `model.matrix()`, the data grid keeps
  # the order of appearance ("b" before "a")
  data(fish, package = "ggeffects")
  d <- fish
  d$f <- factor(c("b", "a")[as.integer(d$camper)])
  d$ch <- as.character(d$f)
  m_f <- GLMMadaptive::mixed_model(
    count ~ child + f,
    random = ~ 1 | persons,
    zi_fixed = ~ child + f,
    data = d,
    family = GLMMadaptive::zi.poisson()
  )
  m_c <- GLMMadaptive::mixed_model(
    count ~ child + ch,
    random = ~ 1 | persons,
    zi_fixed = ~ child + ch,
    data = d,
    family = GLMMadaptive::zi.poisson()
  )
  tidy_out <- function(x) {
    x <- as.data.frame(x)
    x[order(x$x, as.character(x$group)), c("predicted", "conf.low", "conf.high")]
  }
  for (fun in list(ggpredict, ggemmeans)) {
    set.seed(1)
    out_f <- tidy_out(suppressMessages(
      fun(m_f, c("child [0, 1]", "f"), type = "zero_inflated", nsim = 5000, verbose = FALSE)
    ))
    set.seed(1)
    out_c <- tidy_out(suppressMessages(
      fun(m_c, c("child [0, 1]", "ch"), type = "zero_inflated", nsim = 5000, verbose = FALSE)
    ))
    expect_equal(out_c, out_f, tolerance = 0.02, ignore_attr = TRUE)
  }
})
